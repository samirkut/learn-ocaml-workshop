open! Base

type t =
  | Left
  | Up
  | Right
  | Down
[@@deriving sexp_of]

let next_position (t: t) (position:Position.t) : Position.t = 
  match t with
  | Left -> { position with col = position.col - 1 }
  | Right -> { position with col = position.col + 1 }
  | Up -> { position with row = position.row + 1 }
  | Down -> { position with row = position.row - 1 }