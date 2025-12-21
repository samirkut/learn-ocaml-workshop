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

(* TODO: Implement [grow_over_next_steps].

   Read over the documentation of this function in the mli.

   Notice that this function should not actually grow the snake, but only record that we
   should grow the snake one block for the next [by_how_much] squares. *)
let grow_over_next_steps t by_how_much = t

let locations t = t.locations

let head_location t =
   match t.locations with
   | [] -> failwith "Empty snake"
   | hd :: _ -> hd

let set_direction t direction = { t with direction }

(* TODO: Implement [step].

   Read over the documentation of this function in the mli.

   [step] should:
   - move the snake forward one block, growing it and updating [t.locations] if necessary
   - check for self collisions *)
let step t = Some t
