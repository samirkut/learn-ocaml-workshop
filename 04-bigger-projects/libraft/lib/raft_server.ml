open! Core
open Async
open Protocol

let handle_vote () (req : vote_request) : vote_response Deferred.t =
  Log.Global.info "received request for vote %d" req.candidate_id;
  let st = Types.RaftLog.get_state () in
  let resp =
    if
      (not (Types.is_leader st.role))
      && Option.is_none st.voted_for
      && req.term > st.current_term
      && req.last_log_index >= st.commit_index
    then begin
      Types.RaftLog.update_voted_for (Some req.candidate_id);
      { term = req.term; vote_granted = true }
    end
    else { term = 0; vote_granted = false }
  in
  return resp

let handle_append_entries () (req : append_entries_request) :
    append_entries_response Deferred.t =
  Log.Global.info "received append %d entries" (List.length req.entries);
  let st = Types.RaftLog.get_state () in
  let fail_response = { term = st.current_term; success = false } in
  if not (Types.is_follower st.role) then return fail_response
  else if req.term <> st.current_term then return fail_response
  else
    (* only followes handle this
    if req.term = st.current_term
  return (AppendResponse {term=0; success=true}) *)
    return fail_response

let send_append_msg address msg =
  let host, port = Common.host_port_pair address in
  Common.with_rpc_conn ~host ~port (fun conn ->
      Log.Global.info "Sending append message to %s" address;
      Rpc.Rpc.dispatch_exn raft_append_rpc conn msg)

let check_state (cfg : Types.config) =
  Log.Global.info "periodic task run";
  Log.Global.info "using heartbeat duration %f" cfg.heartbeat_interval;
  let st = Types.RaftLog.get_state () in
  let now =
    Time_float.Span.to_sec (Time_float.to_span_since_epoch (Time_float.now ()))
  in
  let min_heartbeat = now -. cfg.heartbeat_interval in
  let heartbeat_buffer = 2.0 in
  match st.role with
  | Leader ->
      Log.Global.info "leader...";
      if Float.(st.last_heartbeat < min_heartbeat) then
        Log.Global.info "need to send heartbeat...";
      let send_tasks =
        List.map cfg.servers ~f:(fun server ->
            if server.server_id <> cfg.server_id then
              let msg =
                {
                  term = st.current_term;
                  leader_id = cfg.server_id;
                  prev_log_index = st.commit_index;
                  prev_log_term = st.current_term;
                  entries = [];
                  leader_commit = st.commit_index;
                }
              in
              send_append_msg server.address msg >>| fun _resp -> ()
            else Deferred.unit)
      in
      Deferred.all_unit send_tasks >>| fun () ->
      Types.RaftLog.update_heartbeat now;
      Log.Global.info "heartbeats sent."
  | Follower ->
      Log.Global.info "follower...";
      if Float.(st.last_heartbeat < min_heartbeat - heartbeat_buffer) then begin
        Log.Global.info
          "no heartbeat received in time, converting to candidate.";
        Types.RaftLog.update_role Types.Candidate
      end;
      Deferred.unit
  | Candidate ->
      Log.Global.info "candidate...";
      Deferred.unit

let start ?(env = ()) ?(stop = Deferred.never ()) ~(cfg : Types.config) () =
  Log.Global.info "Launching periodic task";
  let stop_ivar = Ivar.create () in
  let interval = Time_float.Span.of_sec 1.0 in
  let _ =
    don't_wait_for
      (Common.periodic_loop ~stop:(Ivar.read stop_ivar) ~interval ~f:(fun () ->
           check_state cfg))
  in

  Log.Global.info "Starting raft server on port %d" cfg.raft_port;
  let implementations =
    [
      Rpc.Rpc.implement raft_vote_rpc handle_vote;
      Rpc.Rpc.implement raft_append_rpc handle_append_entries;
    ]
  in
  let implementations =
    Rpc.Implementations.create_exn ~implementations ~on_unknown_rpc:`Raise
  in
  let%bind server =
    Tcp.Server.create ~on_handler_error:`Raise
      (Tcp.Where_to_listen.of_port cfg.raft_port) (fun _addr r w ->
        Rpc.Connection.server_with_close r w
          ~connection_state:(fun _ -> env)
          ~implementations ~on_handshake_error:`Ignore)
  in

  let listening_on = Tcp.Server.listening_on_address server in
  let addr = Socket.Address.Inet.addr listening_on in
  let port = Socket.Address.Inet.port listening_on in
  let listener_address =
    if String.equal (Async.Unix.Inet_addr.to_string addr) "0.0.0.0" then (
      Log.Global.debug "Using 0.0.0.0 a listener. need to resolve";
      let host = Unix.gethostname () in
      sprintf "%s:%d" host port)
    else Socket.Address.to_string listening_on
  in

  Log.Global.info "Server listening on %s" listener_address;
  Deferred.any
    [
      ( stop >>= fun () ->
        Log.Global.info "Stopping raft server";
        Tcp.Server.close server >>| fun () -> Ivar.fill_exn stop_ivar () );
      ( Tcp.Server.close_finished server >>| fun () ->
        Log.Global.info "Raft server closed";
        Ivar.fill_exn stop_ivar () );
    ]
