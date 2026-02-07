open! Core
open Async
open Types

type append_entries_request = {
  term : term;
  leader_id : server_id;
  prev_log_index : index;
  prev_log_term : term;
  entries : entry list;
  leader_commit : index;
}
[@@deriving bin_io]

type append_entries_response = {
  term: term;
  success: bool;
}
[@@deriving bin_io]

type vote_request = {
  term : term;
  candidate_id : server_id;
  last_log_index : index;
  last_log_term : term;
}
[@@deriving bin_io]

type vote_response = {
  term: term;
  vote_granted: bool;
}
[@@deriving bin_io]

let raft_vote_rpc =
  Rpc.Rpc.create ~name:"raft_vote" ~version:1 ~include_in_error_count:Only_on_exn
    ~bin_query:[%bin_type_class: vote_request]
    ~bin_response:[%bin_type_class: vote_response]

let raft_append_rpc =
  Rpc.Rpc.create ~name:"raft_append" ~version:1 ~include_in_error_count:Only_on_exn
    ~bin_query:[%bin_type_class: append_entries_request]
    ~bin_response:[%bin_type_class: append_entries_response]
