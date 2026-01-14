open! Core
open Async

val hello_rpc : (string, string) Rpc.Rpc.t

type request = {
  user_id: int;
  message : string;
}

type response = {
  reply : string;
  timestamp: Time_float_unix.t;
}

val custom_rpc : (request, response) Rpc.Rpc.t