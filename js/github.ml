(*
 * Copyright (c) 2014 Andy Ray <andy.ray@ujamjar.com>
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

module Time = struct
  let now = Unix.gettimeofday
end

module Env = struct
  let debug = false
end

(* An {!Github_s.IO} implementation on top of Lwt and the
   js_of_ocaml [Cohttp_lwt_jsoo] client, for running in a browser. *)
module IO = struct
  open Lwt.Infix

  type 'a t = 'a Lwt.t

  let return = Lwt.return
  let bind = Lwt.bind
  let map f t = Lwt.map f t
  let catch = Lwt.catch
  let fail = Lwt.fail
  let sleep = Js_of_ocaml_lwt.Lwt_js.sleep

  let call ~headers ~body ~chunked meth uri =
    let body = Cohttp_lwt.Body.of_string body in
    Cohttp_lwt_jsoo.Client.call ~headers ~chunked ~body meth uri
    >>= fun (resp, body) ->
    Cohttp_lwt.Body.to_string body
    >|= fun body -> (resp, body)
end

module Github' = Github_core.Make(Env)(Time)(IO)
include Github'

