open! Core
open Sexplib.Std

type server_id = int [@@deriving bin_io, sexp]
type time = float [@@deriving bin_io, sexp]
type duration = float [@@deriving sexp]
type term = int [@@deriving bin_io]
type index = int [@@deriving bin_io]

let heartbeat_interval = 10.

type entry = { term : term; index : index; data : string } [@@deriving bin_io]

type role = Follower | Candidate | Leader
[@@deriving bin_io, show { with_path = false }]

type server_info = { server_id : server_id; address : string } [@@deriving sexp]

type follower_info = {
  server_id : server_id;
  next_index : index;
  match_index : index;
}

type config = {
  server_id : server_id;
  raft_port : int;
  http_port : int;
  heartbeat_interval : duration;
  servers : server_info list;
}
[@@deriving sexp]

let get_server_addr config server_id =
  let info =
    List.find config.servers ~f:(fun item -> item.server_id = server_id)
  in
  Option.map info ~f:(fun i -> i.address)

let is_follower = function Follower -> true | Candidate | Leader -> false
let is_candidate = function Candidate -> true | Follower | Leader -> false
let is_leader = function Leader -> true | Follower | Candidate -> false

module RaftLog = struct
  type t = {
    current_term : term;
    role : role;
    log : entry list;
    commit_index : index;
    last_applied : index;
    last_heartbeat: time;
    (* only while voting *)
    voted_for : server_id option;
    (* for leader only *)
    followers : follower_info list;
  }

  let state =
    ref
      {
        current_term = 0;
        role = Candidate;
        log = [];
        commit_index = 0;
        last_applied = 0;
        last_heartbeat = 0.0;
        voted_for = None;
        followers = [];
      }

  let get_state () = !state

  let update_term (term : term) =
    let st = !state in
    state := { st with current_term = term }

  let update_voted_for voted_for =
    let st = !state in
    state := { st with voted_for }

  let update_heartbeat time = 
    let st = !state in
    state := { st with last_heartbeat = time }

  let update_role role =
    let st = !state in
    state := { st with role }
  
  let reset_followers () =
    let st = !state in
    state := { st with followers = [] }
  
  let add_follower srv_id = 
    let st = !state in
    let follower = { server_id = srv_id; next_index = 0; match_index = 0 } in
    state := { st with followers = follower :: st.followers }

  let is_leader () = is_leader !state.role
end
