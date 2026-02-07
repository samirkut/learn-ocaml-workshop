open! Core
open Async
open Cohttp_async
open Http

let handler ~body:_ (_conn : Socket.Address.Inet.t) (req : Request.t) =
  let uri = Cohttp.Request.uri req in
  let path = Uri.path uri in
  let meth = Request.meth req in
  (match (meth, path) with
    | `GET, "/status" ->
        let st = Types.RaftLog.get_state () in
        let json_val =
          `Assoc
            [
              ("current_term", `Int st.current_term);
              ("commit_index", `Int st.commit_index);
              ("last_applied", `Int st.last_applied);
              ("role", `String (Types.show_role st.role));
              ("is_leader", `Bool (Types.is_leader st.role));
            ]
        in
        let result = Yojson.Safe.to_string json_val in
        Server.respond_string ~status:`OK result
    | `GET, "/" -> Server.respond_string ~status:`OK "Root\n"
    | _ -> Server.respond_string ~status:`Not_found "Not found\n")
  >>| fun resp -> `Response resp

let start ?(stop = Deferred.never ()) ~port () =
  let%bind server =
    Server.create_expert ~on_handler_error:`Raise
      (Async.Tcp.Where_to_listen.of_port port)
      handler
  in
  Log.Global.info "Started http server on port %d" port;
  Deferred.any
    [
      ( stop >>= fun () ->
        Log.Global.info "Stopping http server";
        Server.close server );
      ( Server.close_finished server >>| fun () ->
        Log.Global.info "Raft server closed" );
    ]
