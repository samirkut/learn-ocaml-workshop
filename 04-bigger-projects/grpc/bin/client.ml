open! Core
open Async

let unary ~handler ~encoded_request write_body read_body =
  let payload = Grpc.Message.make encoded_request in
  H2.Body.Writer.write_string write_body payload;
  H2.Body.Writer.close write_body;
  let%bind read_body = read_body in
  let request_buffer = Grpc.Buffer.v () in
  let request_buffer_eof_ivar = Ivar.create () in
  let on_eof () = Ivar.fill_exn request_buffer_eof_ivar () in
  let rec on_read buffer ~off ~len =
    Grpc.Buffer.copy_from_bigstringaf ~src_off:off ~src:buffer
      ~dst:request_buffer ~length:len;
    H2.Body.Reader.schedule_read read_body ~on_read ~on_eof
  in
  H2.Body.Reader.schedule_read read_body ~on_read ~on_eof;
  (* this line is added to get rid of the race condition when calling between ocaml service+client *)
  (* let%bind () = Clock.after (Time_float.Span.of_sec 0.) in *)
  let%bind () = Ivar.read request_buffer_eof_ivar in
  handler (Grpc.Message.extract request_buffer)


let main host port = 
  let socket = Unix.Socket.create Unix.Socket.Type.tcp in
  let%bind addresses = Unix.Addr_info.get ~host ~service:(Int.to_string port) 
      [Unix.Addr_info.AI_FAMILY Unix.PF_INET] in
  let first_address = List.hd_exn addresses in
  let address =
    match first_address.Unix.Addr_info.ai_addr with
    | Unix.ADDR_INET (inet_addr, port) -> `Inet (inet_addr, port)
    | _ -> failwithf "No addresses found for %s:%d" host port ()
  in
  let%bind socket = Unix.Socket.connect socket address in
  let error_handler _ = printf "gRPC client error\n" in
  let%bind connection = H2_async.Client.create_connection ~error_handler socket in
  (* printf "Connecting to gRPC server at %s:%d\n" host port; *)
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
      (unary 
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
  