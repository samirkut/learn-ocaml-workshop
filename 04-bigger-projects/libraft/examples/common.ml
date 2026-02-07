open! Core
open Async

let http_port =
  let open Command.Let_syntax in
  let%map_open port =
    flag "-http-port" (optional int) ~doc:"Port to listen on for API server"
  in
  port

let raft_port =
  let open Command.Let_syntax in
  let%map_open port =
    flag "-raft-port" (optional int) ~doc:"Port to listen for raft traffic"
  in
  port

let config_file =
  let open Command.Let_syntax in
  let%map_open config_file =
    flag "-config" (required string) ~doc:"config file for the raft server"
  in
  config_file

let load_config config_file (raft_port : int option) (http_port : int option) =
  try
    let sexp_str = In_channel.read_all config_file in
    let sexp_cfg = Sexp.of_string sexp_str in
    let cfg = Lib.Types.config_of_sexp sexp_cfg in
    let cfg =
      match raft_port with
      | Some port -> { cfg with raft_port = port }
      | None -> cfg
    in
    let cfg =
      match http_port with
      | Some port -> { cfg with http_port = port }
      | None -> cfg
    in
    Ok cfg
  with
  | Sys_error msg -> Error (Error.of_string msg)
  | exn -> Error (Error.of_exn exn)
