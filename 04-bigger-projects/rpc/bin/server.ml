open! Core
open Async

let hello_impl () name = 
  let response = sprintf "Hello, %s!" name in
  return response

let custom_impl () (req:Protocol.request) : Protocol.response Deferred.t = 
  let reply = sprintf "Received your message: %s" req.message in
  let timestamp = Time_float_unix.now () in
  return { Protocol.reply; timestamp }

let implementations = 
  [ Rpc.Rpc.implement Protocol.hello_rpc hello_impl
  ; Rpc.Rpc.implement Protocol.custom_rpc custom_impl ]

let () = 
  Command.async
    ~summary:"RPC Server"
    Command.Let_syntax.(
      let%map_open
        port = Common.port
      in
      fun () -> 
        Common.start_server 
          ~env:() 
          ~implementations 
          ~port
          ()
    )
  |> Command_unix.run