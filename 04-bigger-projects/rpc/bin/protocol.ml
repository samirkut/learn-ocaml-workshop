open! Core
open Async

let hello_rpc = Rpc.Rpc.create
  ~name:"hello"
  ~version:1
  ~include_in_error_count:Only_on_exn
  ~bin_query: [%bin_type_class: string]
  ~bin_response: [%bin_type_class: string]
;;

type request = {
  user_id : int;
  message : string;
} [@@deriving sexp, bin_io]
;;

type response = {
  reply : string;
  timestamp : Time_float_unix.t;
} [@@deriving sexp, bin_io]
;;

let custom_rpc = Rpc.Rpc.create
  ~name:"custom"
  ~version:1
  ~include_in_error_count:Only_on_exn
  ~bin_query: [%bin_type_class: request]
  ~bin_response: [%bin_type_class: response]