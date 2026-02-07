open! Core
open Async

let rec periodic_loop ~(stop : unit Deferred.t) ~interval ~f =
  if Deferred.is_determined stop then Deferred.unit
  else
    let%bind _ = f () in
    match%bind
      Deferred.choose
        [
          choice (Clock.after interval) (fun () -> `Continue);
          choice stop (fun () -> `Stop);
        ]
    with
    | `Continue -> periodic_loop ~stop ~interval ~f
    | `Stop -> Deferred.unit

let with_rpc_conn ~host ~port f =
  Tcp.with_connection
    ~timeout:(Time_float.Span.of_sec 1.0)
    (Tcp.Where_to_connect.of_host_and_port (Host_and_port.create ~host ~port))
    (fun _ r w ->
      match%bind Rpc.Connection.create r w ~connection_state:(fun _ -> ()) with
      | Error e ->
          eprintf "Failed to establish RPC connection: %s\n" (Exn.to_string e);
          raise e
      | Ok conn -> f conn)

let host_port_pair address =
  let (host, port_str) = match String.split_on_chars address ~on:[ ':' ] with
    | [ h; p ] -> (h, p)
    | [ h ] -> (h, "8881")
    | _ -> failwith ("invalid address format: " ^ address)
  in
  let port = Int.of_string port_str in
  (host, port)