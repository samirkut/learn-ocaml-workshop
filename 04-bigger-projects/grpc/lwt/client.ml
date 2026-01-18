open Grpc_lwt
open Lwt.Syntax

let call_server address port =
  (* Setup Http/2 connection *)
  let* addresses =
    Lwt_unix.getaddrinfo address (string_of_int port)
      [ Unix.(AI_FAMILY PF_INET) ]
  in
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let* () = Lwt_unix.connect socket (List.hd addresses).Unix.ai_addr in
  let error_handler _ = print_endline "error" in
  let* connection =
    H2_lwt_unix.Client.create_connection ~error_handler socket
  in

  (* code generation *)
  let open Ocaml_protoc_plugin in
  let open Proto.Service in
  let open Proto.Timestamp in
  let msg = Mypackage.Message.make ~tags:[] 
              ~payload:"Hello from lwt gRPC client!" 
              ~timestamp:(Google.Protobuf.Timestamp.make ~seconds:1768545795 ()) () in
  let req = Mypackage.SendMessageRequest.make ~topic:"test-topic" ~message:msg () in

  let encode, decode = Service.make_client_functions Mypackage.Broker.sendMessage in
  let enc = encode req |> Writer.contents in
  Client.call ~service:"mypackage.Broker" ~rpc:"SendMessage"
    ~do_request:(H2_lwt_unix.Client.request connection ~error_handler:ignore)
    ~handler:
      (Client.Rpc.unary enc ~f:(fun decoder ->
           let+ decoder = decoder in
           match decoder with
           | Some decoder -> (
               Reader.create decoder |> decode |> function
               | Ok v -> v
               | Error e ->
                   failwith
                     (Printf.sprintf "Could not decode request: %s"
                        (Result.show_error e)))
           | None -> Mypackage.Broker.SendMessage.Response.make ~data:"------" ()))
    ()

let () =
  let open Lwt.Syntax in
  let port = 50051 in
  let address = "localhost" in
  Lwt_main.run
    (let+ res = call_server address port in
     match res with
     | Ok (res, _) -> print_endline res.data
     | Error _ -> print_endline "an error occurred")