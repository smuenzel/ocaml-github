(*
 * Copyright (c) 2015 David Sheets <sheets@alum.mit.edu>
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

open Test_async
open Printf

type hour = {
  year : int;
  month : int;
  day : int;
  hour : int;
}

let archive_base = Uri.of_string "http://data.githubarchive.org/"

let download_hour_file file_name =
  let gz_name = file_name^".gz" in
  let uri = Uri.(resolve "" archive_base (of_string gz_name)) in
  let uri_s = Uri.to_string uri in
  Cohttp_async.Client.get uri
  >>= fun (resp, body) ->
  let status = Cohttp.Response.status resp in
  let status_s = Cohttp.Code.string_of_status status in
  if not (Cohttp.Code.is_success (Cohttp.Code.code_of_status status))
  then fail (Failure (sprintf "Retrieving %s got status %s" uri_s status_s))
  else
    Cohttp_async.Body.to_string body
    >>= fun contents ->
    Async.Writer.save gz_name ~contents
    >>= fun () ->
    let gunzip = sprintf "gunzip %s" gz_name in
    Async.Unix.system gunzip
    >>= (function
      | Ok () -> return file_name
      | Error _ -> fail (Failure (gunzip^" failed"))
    )

let save_hour ({ year; month; day; hour }) =
  (* so close for lexicographic sort... but they still managed to break it *)
  let file_name = sprintf "%d-%02d-%02d-%d.json"
      year month day hour
  in
  if Sys.file_exists file_name
  then return file_name
  else download_hour_file file_name

let parse_events file_name r =
  Async.Pipe.fold (Async.Reader.lines r) ~init:(1,0.)
    ~f:(fun (k,t) event_s ->
      catch
        (fun () ->
           let t0 = Unix.gettimeofday () in
           ignore (Github_j.event_of_string event_s);
           let t1 = Unix.gettimeofday () in
           return (k + 1,t +. t1 -. t0)
        )
        (function
          | Yojson.Json_error msg ->
            eprintf_d "%s\n\nParse failure in %s on event %d:\n%s\n"
              event_s file_name k msg
            >>= fun () ->
            exit 1
          | exn -> fail exn
        )
    )

let parse_hours ~clean hours =
  iter_s (fun hour ->
    save_hour hour
    >>= fun hour_file ->
    Async.Reader.with_file hour_file ~f:(parse_events hour_file)
    >>= fun (k,t) ->
    let eps = (float_of_int k) /. t in
    printf_d "Parsed %d events from %s successfully (%f e/s)\n"
      k hour_file eps
    >>= fun () ->
    if clean then (Sys.remove hour_file; return_unit) else return_unit
  ) hours

let day_of_hour hour =
  let rec next_hour acc = function
    | 24 -> acc
    | k -> next_hour ({ hour with hour = k }::acc) (k+1)
  in
  next_hour [] 0

let parse_cmd year month day hour ~clean =
  let hours = match hour with
    | None  -> day_of_hour { year; month; day; hour=0 }
    | Some hour -> [{ year; month; day; hour }]
  in
  parse_hours ~clean hours

open Cmdliner

let cmd =
  let doc = "the year to query" in
  let docv = "YEAR" in
  let year = Arg.(required & pos 0 (some int) None & info [] ~docv ~doc) in
  let doc = "the 1-indexed month to query" in
  let docv = "MONTH" in
  let month = Arg.(required & pos 1 (some int) None & info [] ~docv ~doc) in
  let doc = "the 1-indexed day to query" in
  let docv = "DAY" in
  let day = Arg.(required & pos 2 (some int) None & info [] ~docv ~doc) in
  let doc = "the 0-indexed hour to query" in
  let docv = "HOUR" in
  let hour = Arg.(value & pos 3 (some int) None & info [] ~docv ~doc) in
  let doc = "clean downloaded files after use" in
  let docv = "CLEAN" in
  let clean = Arg.(value & flag & info ["clean"] ~docv ~doc) in
  let doc = "attempt to parse GitHub Archive events" in
  let man = [
    `S "BUGS";
    `P "Email bug reports to <mirageos-devel@lists.xenproject.org>.";
  ] in
  let term = Term.(const (fun y m d h clean -> Test_async.run (parse_cmd y m d h ~clean))
         $ year $ month $ day $ hour $ clean) in
  let info = Cmd.info "parse_events" ~doc ~man in
  Cmd.v info term

let () = exit @@ Cmd.eval cmd
