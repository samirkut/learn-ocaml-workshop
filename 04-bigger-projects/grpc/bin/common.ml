open Core
open Async

let port = 
  let open Command.Let_syntax in
  let%map_open port = 
    flag "-port" (optional_with_default 50051 int) ~doc:"Port to listen on" in
  port

let host = 
  let open Command.Let_syntax in
  let%map_open host = 
      flag "-host" (optional_with_default "localhost" string) ~doc:" Host to listen on" in
  host

let run_server srv port = 
  let where_to_listen =
    Tcp.Where_to_listen.bind_to Tcp.Bind_to_address.Localhost 
    (Tcp.Bind_to_port.On_port port)
  in
  let conn_handler = H2_async.Server.create_connection_handler
      ~request_handler:(fun _client_addr reqd -> 
        Log.Global.info "handling grpc request";
        Grpc_async.Server.handle_request srv reqd)
      ~error_handler:(fun _client_addr ?request:_ error _ ->
         let msg = match error with
          | `Bad_request -> "Bad Request (H2 Protocol Error)"
          | `Internal_server_error -> "Internal Server Error (H2 Protocol Error)"
          | `Exn exn -> "Exception: " ^ Exn.to_string exn
        in
        Log.Global.error "gRPC server error: %s" msg
      ) in
  let%bind _ = Tcp.Server.create_sock 
      ~on_handler_error:`Raise 
      where_to_listen
      conn_handler 
    in
    Log.Global.info "gRPC server listening on port %d" port;
    Deferred.never ()

let create_client_connection ~host ~port = 
  let%bind socket =
    let%bind addresses = Unix.Addr_info.get ~host ~service:(Int.to_string port) 
      [Unix.Addr_info.AI_FAMILY Unix.PF_INET] in
    let socket = Unix.Socket.create Unix.Socket.Type.tcp in
    let address =
      let sockaddr =
      match addresses with
      | [] ->
          let msg = Printf.sprintf "No addresses found for %s:%d" host port in
          Log.Global.error "%s" msg;
          failwith msg
      | hd :: _ -> hd.Unix.Addr_info.ai_addr
      in
      match sockaddr with
      | Unix.ADDR_INET (inet_addr, port) -> printf "remote address: %s\n" (UnixLabels.string_of_inet_addr inet_addr); `Inet (inet_addr, port)
      | ADDR_UNIX path -> failwithf "Unsupported address type: %s" path ()
    in
    Unix.Socket.connect socket address 
  in
  let error_handler = function
    | `Exn exn -> Log.Global.error "gRPC connection exception: %s" (Exn.to_string exn)
    | `Invalid_response_body_length _ -> 
        Log.Global.error "gRPC connection invalid response body length"
    | `Malformed_response msg -> 
        Log.Global.error "gRPC connection malformed response: %s" msg
    | `Protocol_error (code, s) -> 
        Log.Global.error "gRPC connection protocol error: %s %s" (H2.Error_code.to_string code) s
  in
  H2_async.Client.create_connection ~error_handler socket
