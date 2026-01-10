open Core
open Async

type t = {
  data : string list;
  filter : string;
  selected: string option ref;
}

let create () = 
  { data = []; filter = ""; selected = ref None }

let add_data t new_data =
  { t with data = new_data :: t.data }

let set_filter t new_filter =
  { t with filter = new_filter }

let get_filter t = 
  t.filter

let get_selected t =
  !(t.selected)

let render t = 
  let open Notty.Infix in
  let rgx = Str.regexp @@ sprintf ".*%s.*" t.filter in
  let filtered_data = 
    List.filter t.data ~f:(fun line -> Str.string_match rgx line 0)
  in
  t.selected := (match filtered_data with
    | hd :: _ -> Some hd
    | [] -> None
  );
  let rec write_lines lines output =
    match lines with
    | [] -> return output
    | line :: rest ->
        let output = output <-> Notty.I.string Notty.A.empty line in
        write_lines rest output
  in
  write_lines filtered_data Notty.I.empty