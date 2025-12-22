open! Base

type t =
  { (* [direction] represents the orientation of the snake's head. *)
    direction : Direction.t
  ; (* [extensions_remaining] represents how many more times we should extend the
       snake. *)
    extensions_remaining : int
  ; (* [locations] represents the current set of squares that the snake
       occupies. The first element of the list is the head of the snake. We hold
       as an invariant that [locations] is always non-empty. *)
    locations : Position.t list
  }
[@@deriving sexp_of]

(* Note that at the beginning of the game, the snake will not need to grow at all, so
   [extensions_remaining] should be initialized to 0. *)
let create ~length = 
   let rec init_locations n acc = 
      if n <= 0 then acc
      else init_locations (n-1) ({ Position.row = 0; col = n - 1} :: acc)
   in
   { direction = Direction.Right; extensions_remaining = 0; locations = List.rev (init_locations length []) }

(* Notice that this function should not actually grow the snake, but only record that we
   should grow the snake one block for the next [by_how_much] squares. *)
let grow_over_next_steps t by_how_much = { t with extensions_remaining = t.extensions_remaining + by_how_much }

let locations t = t.locations

let head_location t =
   match t.locations with
   | [] -> failwith "Empty snake"
   | hd :: _ -> hd

let set_direction t direction = { t with direction }

let has_duplicates (list: Position.t list) : bool =
  let sorted = List.sort_and_group list ~compare:Position.compare in
  List.exists sorted ~f:(fun group -> List.length group > 1)

let trim_list_exn lst =
   List.rev lst |> List.tl_exn |> List.rev

(* [step] should:
   - move the snake forward one block, growing it and updating [t.locations] if necessary
   - check for self collisions *)
let step t = 
   let new_head = Direction.next_position t.direction (head_location t) in
   let new_locations = if t.extensions_remaining > 0 then
      new_head :: t.locations
   else
      new_head :: (trim_list_exn t.locations)
   in
   let new_extensions = max 0 (t.extensions_remaining - 1) in
   if has_duplicates new_locations then
      None
   else
      Some { t with locations = new_locations; extensions_remaining = new_extensions }