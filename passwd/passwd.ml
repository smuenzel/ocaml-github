let get ~prompt =
  (* Toggle terminal echo off synchronously around the read. *)
  let term_io = Unix.tcgetattr Unix.stdin in
  Unix.tcsetattr Unix.stdin Unix.TCSANOW { term_io with Unix.c_echo = false };
  print_string prompt;
  flush stdout;
  Async.Deferred.map
    (Async.Reader.read_line (Lazy.force Async.Reader.stdin))
    ~f:(fun res ->
      Unix.tcsetattr Unix.stdin Unix.TCSANOW term_io;
      print_newline ();
      match res with `Ok line -> line | `Eof -> "")

let get_if_unset ~prompt = function
  | None -> get ~prompt
  | Some p -> Async.Deferred.return p
