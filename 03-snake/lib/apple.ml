open! Base

type t = { location : Position.t } [@@deriving sexp_of]

let location t = t.location

let create ~height ~width ~invalid_locations = 
   (* let max_hops = height * width in
   let rec next_pos (pos:Position.t) (hop_count: int) : (t option) =
      if hop_count > max_hops then None
      else if pos.row >= height then 
         next_pos { col = 0; row = 0 } (hop_count + 1)
      else if pos.col >= width then 
         next_pos { col = 0; row = pos.row + 1 } (hop_count + 1)
      else if List.mem invalid_locations pos ~equal:Position.equal then 
         next_pos { col = pos.col + 1; row = pos.row } (hop_count + 1)
      else Some { location = pos }
   in
   let pos = {Position.row = Random.int height; col = Random.int width} in 
   next_pos pos 0 *)
   let possible_locations =
    List.concat_map (List.range 0 height) ~f:(fun row ->
        List.map (List.range 0 width) ~f:(fun col -> { Position.row; col }))
    |> List.filter ~f:(fun pos ->
           not (List.mem invalid_locations pos ~equal:[%compare.equal: Position.t]))
   in
   match possible_locations with
   | [] -> None
   | _ -> Some { location = List.random_element_exn possible_locations }
