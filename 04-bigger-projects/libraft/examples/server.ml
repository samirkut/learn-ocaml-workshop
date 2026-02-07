open! Core
open Async

let main (cfg : Lib.Types.config) =
  let%bind _ =
    Deferred.any
      [
        Lib.Http_server.start ~port:cfg.http_port ();
        Lib.Raft_server.start ~cfg:cfg ();
      ]
  in
  Log.Global.info "Finished task" |> return

let () =
  Command.async ~summary:"Starting Raft server"
    Command.Let_syntax.(
      let%map_open http_port = Common.http_port
      and raft_port = Common.raft_port
      and config_file = Common.config_file in
      fun () ->
        let cfg = Common.load_config config_file http_port raft_port in
        match cfg with
        | Ok cfg -> main cfg
        | Error exn ->
            Log.Global.error "Error parsing config: %s"
              (Error.to_string_hum exn);
            Deferred.unit)
  |> Command_unix.run
