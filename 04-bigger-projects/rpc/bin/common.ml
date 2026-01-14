open! Core
open Async

let port = 
  let open Command.Let_syntax in
  let%map_open port = 
    flag "-port" (optional_with_default 8080 int) ~doc:" Port to listen on" in
  port

let host_port_pair = 
  let open Command.Let_syntax in
  let%map_open 
    port = port 
  and
    host = 
      flag "-host" (optional_with_default "localhost" string) ~doc:" Host to listen on" in
  (host, port)

let with_rpc_conn ~host ~port f = 
  Tcp.with_connection
    ~timeout:(Time_float.Span.of_sec 1.0)
    (Tcp.Where_to_connect.of_host_and_port
       (Host_and_port.create ~host ~port))
    (fun _ r w -> 
      match%bind Rpc.Connection.create r w ~connection_state:(fun _ -> ()) with
      | Error e -> 
          eprintf "Failed to establish RPC connection: %s\n" (Exn.to_string e);
          raise e
      | Ok conn -> f conn
    )

let start_server ~env ?(stop=Deferred.never ()) ~implementations ~port () =
  Log.Global.info "Starting RPC server on port %d" port;
  let implementations = Rpc.Implementations.create_exn
    ~implementations
    ~on_unknown_rpc:`Raise
  in
  let%bind server = 
    Tcp.Server.create
      ~on_handler_error:`Raise
      (Tcp.Where_to_listen.of_port port)
      (fun _addr r w ->
        Rpc.Connection.server_with_close r w 
          ~connection_state:(fun _ -> env)
          ~implementations
          ~on_handshake_error:`Ignore
      )
  in
  Log.Global.info "Server listening on port %d" port;
  Deferred.any [
    (stop >>= fun () -> Log.Global.info "Stopping server"; Tcp.Server.close server);
    (Tcp.Server.close_finished server >>| fun () -> Log.Global.info "Server closed");
  ]