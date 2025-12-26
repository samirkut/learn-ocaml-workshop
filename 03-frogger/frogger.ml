open Base
open Scaffold

(* When you start the exercise, the compiler will complain that Frog.create,
 * World.create and create_frog are unused. You can remove this attribute once
 * you get going. *)
[@@@warning "-32"]
(* unused constructor in Game_state for now *)
[@@@warning "-37"]

module Frog = struct
  type t =
    { position : Position.t
    } [@@deriving fields]

  let create = Fields.create
end

module Non_frog_character = struct
  module Kind = struct
    type t = 
    | Car
    | Log
  end
  type t =
    { horizontal_speed : int
    ; position         : Position.t
    ; kind             : Kind.t
    ; image            : Image.t
    } [@@deriving fields]

    let create = Fields.create
end

module Game_state = struct
  type t = 
  | Playing
  | Won
  | Lost
  [@@deriving compare]
end

module World = struct
  type t =
    { frog  : Frog.t
    ; state : Game_state.t
    ; nfcs  : Non_frog_character.t list
    } [@@deriving fields]

  let create = Fields.create
end

let create_frog () =
  let position = 
    Position.create ~x:(Board.num_cols/2) ~y:0
  in
  Frog.create ~position
;;

let create_nfcs () = 
  let make_nfc kind row_idx col (direction_sign:int) : (Non_frog_character.t) = 
    let max_speed = 1 in
    let image =
      match kind, direction_sign with
      | Non_frog_character.Kind.Car, 1 -> Image.Car1_right
      | Non_frog_character.Kind.Car, -1 -> Image.Car1_left
      | Non_frog_character.Kind.Log, 1 -> Image.Log1
      | Non_frog_character.Kind.Log, -1 -> Image.Log2
      | _ -> Image.Car1_right  (* default case, should not happen *)
    in
    Non_frog_character.create
      ~horizontal_speed:(direction_sign * (1 + Random.int max_speed))
      ~position: (Position.create ~x:col ~y:row_idx)
      ~kind
      ~image
  in
  let make_nfc_for_row row_idx kind =
    let num_nfcs_per_row = 3 in
    let direction_sign = if Random.bool () then 1 else -1 in
    let start_pos = Random.int Board.num_cols in
    let spacing_between_nfcs = match kind with
      | Non_frog_character.Kind.Car -> 1 + Random.int 3
      | Non_frog_character.Kind.Log -> 1
    in
    List.init num_nfcs_per_row ~f:(fun i ->
      let col = (start_pos + i * spacing_between_nfcs) % Board.num_cols in
      make_nfc kind row_idx col direction_sign
    )
  in
  List.mapi Board.rows ~f:(fun row_idx row ->
    match row with
    | Board.Row.Road ->
        make_nfc_for_row row_idx Non_frog_character.Kind.Car
    | Board.Row.River ->
        make_nfc_for_row row_idx Non_frog_character.Kind.Log
    | Board.Row.Safe_strip -> [])
    |> List.concat

let create () =
  World.create
    ~frog:(create_frog ())
    ~state:Game_state.Playing
    ~nfcs:(create_nfcs ())
;;

let pos_is_in_river (pos: Position.t) : bool =
  match List.nth_exn Board.rows pos.y with
  | Board.Row.River -> true
  | _ -> false
;;

let should_die frog_pos (collision_result: Non_frog_character.t option) = 
  let frog_is_in_river = pos_is_in_river frog_pos in
  match collision_result with
  | Some { kind = Car; _} -> true
  | Some { kind = Log; _} -> false
  | None -> frog_is_in_river
;;

let should_win (frog_pos: Position.t) =
  frog_pos.y = (List.length Board.rows - 1)
;;

let compute_game_state (frog_pos: Position.t) (collision_result: Non_frog_character.t option) = 
  if should_win frog_pos then Game_state.Won
  else if should_die frog_pos collision_result then Game_state.Lost
  else Game_state.Playing

let detect_collision (frog_pos : Position.t) (nfcs : Non_frog_character.t list) : Non_frog_character.t option =
  List.find nfcs ~f:(fun nfc ->
      frog_pos.y = nfc.position.y && nfc.position.x = frog_pos.x
  )

let tick (world : World.t) =
  match world.state with
  | Game_state.Won | Game_state.Lost -> world
  | Game_state.Playing -> 
    let new_nfcs = 
      List.map world.nfcs ~f:(fun nfc ->
        let new_x = (nfc.position.x + nfc.horizontal_speed) % Board.num_cols in
        let new_position = Position.create ~x:new_x ~y:nfc.position.y in
        {nfc with position = new_position }
      ) in
    let collision_result_before = detect_collision world.frog.position world.nfcs in
    let new_frog = 
      let new_position =
        let dx =
          match collision_result_before with
          | Some { kind = Non_frog_character.Kind.Log; horizontal_speed; _ } -> horizontal_speed
          | _ -> 0
        in
        Position.create ~x:((world.frog.position.x + dx) % Board.num_cols) ~y:world.frog.position.y
      in
      Frog.create ~position:new_position
    in
    let collision_result_after = detect_collision new_frog.position new_nfcs in
    let new_game_state = compute_game_state new_frog.position collision_result_after in
    World.create ~frog:new_frog ~state:new_game_state ~nfcs:new_nfcs
;;

let clamp ~min ~max value =
  if value < min then min
  else if value > max then max
  else value

let handle_input (world : World.t) (key : Key.t) =
  match world.state with
  | Game_state.Won | Game_state.Lost -> world
  | Game_state.Playing ->
    let new_frog = 
      let num_rows = List.length Board.rows in
      let new_position =
      match key with
      | Key.Arrow_up    -> { world.frog.position with y = clamp ~min:0 ~max:(num_rows-1) (world.frog.position.y + 1) }
      | Key.Arrow_down  -> { world.frog.position with y = clamp ~min:0 ~max:(num_rows-1) (world.frog.position.y - 1) }
      | Key.Arrow_left  -> { world.frog.position with x = clamp ~min:0 ~max:(Board.num_cols-1) (world.frog.position.x - 1) }
      | Key.Arrow_right -> { world.frog.position with x = clamp ~min:0 ~max:(Board.num_cols-1) (world.frog.position.x + 1) }
      in
      Frog.create ~position:new_position
    in
    let new_game_state =
      let collision_result = detect_collision new_frog.position world.nfcs in
      compute_game_state new_frog.position collision_result
    in
    { world with frog = new_frog; state = new_game_state }
;;

let draw (world : World.t) =
  let draw_frog =
    match world.state with
    | Game_state.Playing -> (Image.Frog_up, world.frog.position)
    | Game_state.Won     -> (Image.Confetti, world.frog.position)
    | Game_state.Lost    -> (Image.Skull_and_crossbones, world.frog.position)
  in 
  let draw_nfcs =
    List.map world.nfcs ~f:(fun nfc -> (nfc.image, nfc.position))
  in
  draw_nfcs @ [draw_frog]
;;

let handle_event (world : World.t) (event : Event.t) =
  match event with
  | Tick -> tick world
  | Keypress k -> handle_input world k
;;

let finished (world : World.t) =
  not ([%compare.equal: Game_state.t] world.state  Game_state.Playing)
;;
