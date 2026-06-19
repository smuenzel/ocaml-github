(* Async helpers shared by the test executables, replacing the small
   slice of Lwt vocabulary the tests used to rely on. The
   deferred-returning prints are named [printf_d]/[eprintf_d] so that
   opening this module does not shadow the synchronous [Printf]
   functions. *)

let run d = Async.Thread_safe.block_on_async_exn (fun () -> d)
let return = Async.Deferred.return
let return_unit = Async.Deferred.return ()
let fail (e : exn) : 'a Async.Deferred.t = raise e
let ( >>= ) x f = Async.Deferred.bind x ~f
let ( >|= ) x f = Async.Deferred.map x ~f

let catch f handler =
  Async.Monitor.try_with ~extract_exn:true f >>= function
  | Ok x -> return x
  | Error exn -> handler exn

let iter_s f l = Async.Deferred.List.iter ~how:`Sequential l ~f
let sleep sec = Async.Clock.after (Core.Time_float.Span.of_sec sec)

let printf_d fmt =
  Printf.ksprintf
    (fun s -> print_string s; flush Stdlib.stdout; return ()) fmt
let eprintf_d fmt =
  Printf.ksprintf
    (fun s -> prerr_string s; flush Stdlib.stderr; return ()) fmt
