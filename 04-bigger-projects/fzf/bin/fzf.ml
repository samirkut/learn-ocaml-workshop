open Core
open! Async
open Notty_async

let data_input stdin = 
  Pipe.create_reader ~close_on_exception:false
    (fun writer ->
      Deferred.repeat_until_finished () (fun () ->
      let rec loop () =
        let%bind line = Async_unix.Reader.read_line stdin in
        match line with
        | `Eof -> 
            Pipe.close writer; return (`Finished ())
        | `Ok str -> let%bind () = Pipe.write writer (`Data str) in loop ()
      in
        loop ()
      )
    )
;;

let tty_input events =
  Pipe.create_reader ~close_on_exception:false
    (fun writer ->
      let send_eof () = 
        Pipe.close writer; 
        return (`Finished ())
      in
      Deferred.repeat_until_finished () (fun () ->
        let rec loop () =
          let%bind event = Pipe.read events in
          match event with
          | `Eof -> send_eof ()
          | `Ok (`Key (`ASCII 'C', [ `Ctrl ])) -> 
             send_eof ()  (* Exit on Ctrl-C *)
          | `Ok (`Key (`Enter, [])) -> 
            send_eof ()  (* Exit on Enter *)
          | `Ok (`Key (`ASCII ch, [])) -> 
            let%bind () = Pipe.write writer (`TtyInput ch) in
            loop ()
          | _ -> loop ()  (* Ignore other events *)
        in
          loop ()
      )
    )
;;

let main () =
  let stdin = Lazy.force Async_unix.Reader.stdin in
  let data = data_input stdin in
  let%bind dev_tty_inp = Async_unix.Reader.open_file "/dev/tty" in
  let%bind dev_tty_out = Async_unix.Writer.open_file "/dev/tty" in
  let%bind term = Term.create ~reader:dev_tty_inp ~writer:dev_tty_out () in
  let events = Term.events term in
  let tty = tty_input events in
  let draw_output model =
    let%bind img = Model.render model in
    let%bind _ = Term.image term img in
    Deferred.unit
  in
  let combined = Pipe.interleave ~close_on:`All_inputs_closed [data; tty] in
  let rec process_events model =
    Pipe.read combined >>= function
    | `Eof -> 
        let%bind () = Term.release term in
        let%bind () = Pipe.closed events in
        begin
        match Model.get_selected model with
        | Some selection -> printf "%s\n" selection
        | None -> ()
        end;
        Deferred.unit
    | `Ok (`Data str) -> 
        let model = Model.add_data model str in
        let%bind () = draw_output model in
        model |> process_events 
    | `Ok (`TtyInput ch) -> 
        let model = Model.set_filter model (Model.get_filter model ^ Char.to_string ch) in
        let%bind () = draw_output model in
        model |> process_events
  in
  process_events (Model.create ())

let () = 
  Command.async
    ~summary:"Fuzzy finder"
    (Command.Param.return main)
  |> Command_unix.run
