open! Base

type t = { location : Position.t } [@@deriving sexp_of]

let location t = t.location

let create ~height ~width ~invalid_locations = 
   let random_pos () : (Position.t) = { row = Random.int height; col = Random.int width } in
   let rec next_pos (pos:Position.t) : (t option) =
      if pos.row >= height then None
      else if pos.col >= width then 
         next_pos { col = 0; row = pos.row + 1 }
      else if List.mem invalid_locations pos ~equal:Position.equal then 
         next_pos { col = pos.col + 1; row = pos.row } 
      else Some { location = pos }
   in
   let pos = random_pos () in 
   next_pos pos   