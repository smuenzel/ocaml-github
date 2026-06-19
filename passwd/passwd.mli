val get : prompt:string -> string Async.Deferred.t

val get_if_unset : prompt:string -> string option -> string Async.Deferred.t
