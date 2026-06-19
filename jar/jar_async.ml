(*
 * Copyright (c) 2014 Anil Madhavapeddy <anil@recoil.org>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *
 *)

(* Async helpers shared by the [git-jar] command-line tools. They
   provide the small slice of Lwt vocabulary the tools used to rely
   on, translated to Jane Street's Async. *)

(* Run an Async computation to completion synchronously, as a drop-in
   replacement for [Lwt_main.run]. *)
let run d = Async.Thread_safe.block_on_async_exn (fun () -> d)

(* A deferred-returning [printf] to stdout, replacing [Lwt_io.printf].
   It is intentionally kept out of {!Syntax} so that opening that
   module does not shadow the synchronous [Printf.printf]. *)
let printf fmt =
  Printf.ksprintf
    (fun s -> print_string s; flush Stdlib.stdout; Async.Deferred.return ())
    fmt

(* Read one line from stdin, replacing [Lwt_io.read_line Lwt_io.stdin].
   Returns the empty string at end of input. *)
let read_line () =
  Async.Deferred.map
    (Async.Reader.read_line (Lazy.force Async.Reader.stdin))
    ~f:(function `Ok line -> line | `Eof -> "")

module Syntax = struct
  let return = Async.Deferred.return
  let return_unit = Async.Deferred.return ()
  let ( >>= ) x f = Async.Deferred.bind x ~f
  let ( >|= ) x f = Async.Deferred.map x ~f
  let iter_s f l = Async.Deferred.List.iter ~how:`Sequential l ~f
  let fold_left_s f init l = Async.Deferred.List.fold l ~init ~f
end
