open Async

val port : int Command.Param.t
val host : string Command.Param.t

val run_server : Grpc_async.Server.t -> int -> 'a Deferred.t

val create_client_connection
: host:string 
-> port:int 
-> Socket.Address.Inet.t H2_async.Client.t Deferred.t
