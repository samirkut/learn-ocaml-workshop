open! Core
open Async

let say_hello ~host ~port name =
  Common.with_rpc_conn ~host ~port (fun conn ->
    let%map response = Rpc.Rpc.dispatch_exn Protocol.hello_rpc conn name in
    printf "Server says: %s\n" response
  )

let send_request ~host ~port user_id message =
  Common.with_rpc_conn ~host ~port (fun conn ->
    let request = { Protocol.user_id; message } in
    let%map response = Rpc.Rpc.dispatch_exn Protocol.custom_rpc conn request in
    printf "Server reply: %s at %s\n"
      response.reply
      (Time_float_unix.to_string response.timestamp)
  )

let () = 
  Command.async
    ~summary:"RPC Client"
    Command.Let_syntax.(
      let%map_open
        (host, port) = Common.host_port_pair
      in
      fun () -> 
        say_hello ~host ~port "hello from client"
        >>= fun () ->
        send_request ~host ~port 42 "This is a custom message"
    )
  |> Command_unix.run