open! Core
open Async

let send_message buffer = 
  let open Ocaml_protoc_plugin in
  let open Proto.Service in
  (* let decode, encode = Service.make_service_functions Mypackage.Broker.sendMessage in *)
  let request = Reader.create buffer |> Mypackage.SendMessageRequest.from_proto |> function
    | Ok req -> req
    | Error e -> failwith (Printf.sprintf "Failed to decode request: %s" (Result.show_error e))
  in
  let payload = match request.message with
  | None -> failwith "Received empty request"
  | Some msg -> Log.Global.info "Received message: %s" msg.payload; msg.payload
  in
  let reply = Mypackage.SendMessageResponse.make ~success:true ~data:("Message received: " ^ payload) () in
  (* let%bind _ = Clock.after (Time_float.Span.of_sec 3.) in *)
  Log.Global.info "Sending reply...";
  return (Grpc.Status.(v OK), Some(Mypackage.SendMessageResponse.to_proto reply |> Writer.contents))  

let grpc_server = 
  let broker_service = Grpc_async.Server.Service.(
    v () 
    |> add_rpc ~name:"SendMessage" ~rpc:(Grpc_async.Server.Rpc.Unary send_message) 
    |> handle_request
  ) in
  Grpc_async.Server.(
    v () |> add_service ~name:"mypackage.Broker" ~service:broker_service
  )

let () =
  Command.async
    ~summary:"gRPC server"
    Command.Let_syntax.(
      let%map_open port = Common.port in
      fun () -> Common.run_server grpc_server port
    )
  |> Command_unix.run
