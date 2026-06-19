(*
 * Copyright (c) 2012-2014 Anil Madhavapeddy <anil@recoil.org>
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
  let debug = try Unix.getenv "GITHUB_DEBUG" <> "0" with _ -> false
end

(* An {!Github_s.IO} implementation on top of Jane Street's Async and
   the [Cohttp_async] client. *)
module IO = struct
  open Async

  type 'a t = 'a Deferred.t

  let return = Deferred.return
  let bind t f = Deferred.bind t ~f
  let map f t = Deferred.map t ~f
  let fail exn = raise exn

  let catch f handler =
    Monitor.try_with ~extract_exn:true f
    >>= function
    | Ok x -> Deferred.return x
    | Error exn -> handler exn

  let sleep sec = Clock.after (Core.Time_float.Span.of_sec sec)

  let call ~headers ~body ~chunked meth uri =
    let body = Cohttp_async.Body.of_string body in
    Cohttp_async.Client.call ~headers ~chunked ~body meth uri
    >>= fun (resp, body) ->
    Cohttp_async.Body.to_string body
    >>| fun body -> (resp, body)
end

include Github_core.Make(Env)(Time)(IO)
