open Base

type t =
  { board : Filled_square.t option array array
  ; height : int
  ; width : int
  }

let create ~height ~width =
  { board = Array.make_matrix ~dimx:width ~dimy:height None; height; width }
;;

let get t { Point.col; row } = t.board.(col).(row)
let set t { Point.col; row } value = t.board.(col).(row) <- value

let mark_squares_that_are_sweepable t =
  (* At the end of this function, all filled_squares that are part of
     completed squares (i.e. four tiles in a square arrangement that are all of
     the same colors) should be in sweeper state [To_sweep], and all other
     squares should be [Unmarked].

     Note that, for example, a 2x3 rectangle of all the same color should also
     be marked by these criteria. *)
  let rows = List.range 0 (t.height - 1) in
  let cols = List.range 0 (t.width - 1) in
  List.iter rows ~f:(fun row ->
    List.iter cols ~f:(fun col ->
      let bottom_left = get t { Point.row; col } in
      let bottom_right = get t { Point.row; col = col + 1 } in
      let top_left = get t { Point.row = row + 1; col } in
      let top_right = get t { Point.row = row + 1; col = col + 1 } in
      match bottom_left, bottom_right, top_left, top_right with
      | Some bl, Some br, Some tl, Some tr ->
        if Color.equal bl.color br.color
            && Color.equal bl.color tl.color
            && Color.equal bl.color tr.color
        then
          begin
            Filled_square.to_sweep bl;
            Filled_square.to_sweep br;
            Filled_square.to_sweep tl;
            Filled_square.to_sweep tr
          end
      | _ -> ()
    )
  )

;;

let remove_squares t =
  (* TODO: remove any squares marked as [Swept] from the board.  Gravity should
     be applied appropriately. This is the function that is called by the
     [Sweeper.t] to clear squares from the board.

     At the end of this function, we should call
     [mark_squares_that_are_sweepable] so that we ensure that we leave the board
     in a valid state.  *)
  let rows = List.range 0 t.height in
  let cols = List.range 0 t.width in
  
  List.iter cols ~f:(fun col ->
    let collapsed_list = List.fold rows ~init:[] ~f:(fun acc row ->
      match get t { Point.row; col } with
      | Some square ->
        if Filled_square.Sweeper_state.equal
            square.sweeper_state
            Filled_square.Sweeper_state.Swept
        then acc
        else square :: acc
      | None -> acc
    ) in
    let length = List.length collapsed_list in
    List.iter rows ~f:(fun row ->
      if row < length then
        set t { Point.row; col } (Some (List.nth_exn collapsed_list row))
      else
        set t { Point.row; col } None
    )
  );
  
  mark_squares_that_are_sweepable t
;;

let add_piece_and_apply_gravity t ~(moving_piece:Moving_piece.t) ~col =
  (* chech that the piece can be added *)
  let find_row col =
    List.find (List.range 0 (t.height - 1)) ~f:(fun row ->
      match get t { Point.col; row } with
      | None -> true
      | Some _ -> false)
  in
  match find_row col, find_row (col + 1) with
  | None, _ | _, None -> false
  | Some left_row, Some right_row ->
      set t { Point.col; row = left_row } (Some moving_piece.bottom_left);
      set t { Point.col = col + 1; row = right_row } (Some moving_piece.bottom_right);
      set t { Point.col; row = left_row + 1 } (Some moving_piece.top_left);
      set t { Point.col = col + 1; row = right_row + 1 } (Some moving_piece.top_right);
      mark_squares_that_are_sweepable t;
      true
;;

let is_empty t point =
  match get t point with
  | None -> true
  | Some _ -> false
;;

(* Tests *)
let is_filled_with_color t ~row ~col color =
  match get t { Point.row; col } with
  | None -> false
  | Some square -> Color.equal color square.color
;;

let is_marked t ~row ~col =
  match get t { Point.row; col } with
  | None -> false
  | Some square ->
    Filled_square.Sweeper_state.equal
      square.Filled_square.sweeper_state
      Filled_square.Sweeper_state.To_sweep
;;

let test_piece =
  { Moving_piece.top_left = Filled_square.create Color.Orange
  ; top_right = Filled_square.create Color.White
  ; bottom_left = Filled_square.create Color.White
  ; bottom_right = Filled_square.create Color.White
  }
;;

let%test "Testing add_piece_and_apply_gravity add one..." =
  let t = create ~height:4 ~width:4 in
  add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0
  && is_filled_with_color t ~row:0 ~col:0 Color.White
  && is_filled_with_color t ~row:0 ~col:1 Color.White
  && is_filled_with_color t ~row:1 ~col:0 Color.Orange
  && is_filled_with_color t ~row:1 ~col:1 Color.White
;;

let%test "Testing add_piece_and_apply_gravity add many..." =
  let t = create ~height:4 ~width:4 in
  add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0
  && add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0
  && not (add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0)
;;

let test_removable_piece =
  { Moving_piece.top_left = Filled_square.create Color.White
  ; top_right = Filled_square.create Color.White
  ; bottom_left = Filled_square.create Color.White
  ; bottom_right = Filled_square.create Color.White
  }
;;

let%test "Testing mark_squares_that_are_sweepable..." =
  let t = create ~height:4 ~width:4 in
  assert (add_piece_and_apply_gravity t ~moving_piece:test_removable_piece ~col:0);
  assert (add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0);
  mark_squares_that_are_sweepable t;
  is_marked t ~row:0 ~col:0
  && is_marked t ~row:0 ~col:1
  && is_marked t ~row:1 ~col:0
  && is_marked t ~row:1 ~col:1
  && is_marked t ~row:2 ~col:0
  && is_marked t ~row:2 ~col:1
  && (not (is_marked t ~row:3 ~col:0))
  && not (is_marked t ~row:3 ~col:1)
;;

let sweep_board t =
  Array.iter t.board ~f:(fun row ->
      Array.iter row ~f:(fun square ->
          Option.iter square ~f:(fun square -> ignore (Filled_square.sweep square))))
;;

let%test "Testing Remove_squares..." =
  let t = create ~height:4 ~width:4 in
  assert (add_piece_and_apply_gravity t ~moving_piece:test_removable_piece ~col:0);
  assert (add_piece_and_apply_gravity t ~moving_piece:test_piece ~col:0);
  mark_squares_that_are_sweepable t;
  sweep_board t;
  remove_squares t;
  is_filled_with_color t ~row:0 ~col:0 Color.Orange
  && is_filled_with_color t ~row:0 ~col:1 Color.White
;;
