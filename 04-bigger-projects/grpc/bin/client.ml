open! Core
open Async

let main host port = 
  printf "Connecting to gRPC server at %s:%d\n" host port;
  let%bind connection = Common.create_client_connection ~host ~port in
  let open Ocaml_protoc_plugin in
  let open Proto.Service in
  let open Proto.Timestamp in
  let msg = Mypackage.Message.make ~tags:[] 
              ~payload:"Hello from gRPC client!" 
              ~timestamp:(Google.Protobuf.Timestamp.make ~seconds:1768545795 ()) () in
  let req = Mypackage.SendMessageRequest.make ~topic:"test-topic" ~message:msg () in
  let encode, decode = Service.make_client_functions Mypackage.Broker.sendMessage in
  let encoded_request = encode req |> Writer.contents in
  let%bind result = Grpc_async.Client.call 
    ~service:"mypackage.Broker" 
    ~rpc:"SendMessage" 
    ~do_request:(H2_async.Client.request connection ~error_handler:ignore)
    ~handler:
      (Grpc_async.Client.Rpc.unary 
        ~encoded_request
        ~handler:
          (function
          | None -> return (Mypackage.SendMessageResponse.make ~success:false ~data:"------" ())
          | Some response -> 
            return (Reader.create response |> decode |> function
              | Ok resp -> resp
              | Error e -> failwithf "Failed to decode response: %s" (Result.show_error e) () )
          )
      )
    () in
    let _ = match result with
    | Ok (resp, st) -> printf "Resp Data: %s\nSuccess: %B\nGRPC Status: %s\n" resp.data resp.success (Grpc.Status.show st)
    | Error st -> printf "Failed to send message. H2 status: %s\n" (H2.Status.to_string st)
    in 
    return ()


(* let () =
  Command.async
    ~summary:"gRPC client"
      Command.Let_syntax.(
      let%map_open
        host = Common.host and port = Common.port
      in
        fun() -> main host port
      )

  |> Command_unix.run *)

  let () =
    let host = "localhost" in
    let port = 50051 in
    don't_wait_for (
      let%bind _ = main host port in 
      Async.exit 0
    );
    never_returns(Scheduler.go ())
  