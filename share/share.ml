module Buf_read = Eio.Buf_read

type range = { first : int; last : int }

let range ~size header =
  match String.split_on_char '=' (String.trim header) with
  | [ unit; spec ] when String.equal (String.lowercase_ascii unit) "bytes" -> (
      match String.split_on_char '-' spec with
      | [ ""; suffix ] -> (
          match int_of_string_opt suffix with
          | Some n when n > 0 && size > 0 ->
              Some { first = Int.max 0 (size - n); last = size - 1 }
          | _ -> None)
      | [ first; "" ] -> (
          match int_of_string_opt first with
          | Some first when first >= 0 && first < size ->
              Some { first; last = size - 1 }
          | _ -> None)
      | [ first; last ] -> (
          match (int_of_string_opt first, int_of_string_opt last) with
          | Some first, Some last
            when first >= 0 && first <= last && first < size ->
              Some { first; last = Int.min last (size - 1) }
          | _ -> None)
      | _ -> None)
  | _ -> None

let content_type name =
  match String.lowercase_ascii (Filename.extension name) with
  | ".mp4" -> "video/mp4"
  | ".m4v" -> "video/x-m4v"
  | ".mov" -> "video/quicktime"
  | _ -> "application/octet-stream"

let chunk_size = 64 * 1024

let respond socket ~status ~headers =
  let head =
    String.concat ""
      (("HTTP/1.1 " ^ status ^ "\r\n")
      :: List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers)
    ^ "\r\n"
  in
  Eio.Flow.copy_string head socket

let send_bytes file socket ~first ~last =
  let buffer = Cstruct.create chunk_size in
  let rec go offset =
    if offset <= last then (
      let n = Int.min chunk_size (last - offset + 1) in
      let part = Cstruct.sub buffer 0 n in
      Eio.File.pread_exact file
        ~file_offset:(Optint.Int63.of_int offset)
        [ part ];
      Eio.Flow.write socket [ part ];
      go (offset + n))
  in
  go first

let rec headers input acc =
  match Buf_read.line input with
  | "" -> List.rev acc
  | line -> (
      match String.index_opt line ':' with
      | Some i ->
          headers input
            (( String.lowercase_ascii (String.sub line 0 i),
               String.trim
                 (String.sub line (i + 1) (String.length line - i - 1)) )
            :: acc)
      | None -> headers input acc)

let handle path ~name ~size socket =
  let input = Buf_read.of_flow socket ~max_size:65536 in
  Eio.Path.with_open_in path @@ fun file ->
  let rec serve () =
    let request = Buf_read.line input in
    let fields = headers input [] in
    (match String.split_on_char ' ' request with
    | [ meth; target; _ ]
      when String.equal target ("/" ^ name)
           && (String.equal meth "GET" || String.equal meth "HEAD") -> (
        let body = String.equal meth "GET" in
        let common =
          [ ("Content-Type", content_type name); ("Accept-Ranges", "bytes") ]
        in
        match List.assoc_opt "range" fields with
        | None ->
            respond socket ~status:"200 OK"
              ~headers:(common @ [ ("Content-Length", string_of_int size) ]);
            if body && size > 0 then
              send_bytes file socket ~first:0 ~last:(size - 1)
        | Some header -> (
            match range ~size header with
            | Some { first; last } ->
                respond socket ~status:"206 Partial Content"
                  ~headers:
                    (common
                    @ [
                        ("Content-Length", string_of_int (last - first + 1));
                        ( "Content-Range",
                          Printf.sprintf "bytes %d-%d/%d" first last size );
                      ]);
                if body then send_bytes file socket ~first ~last
            | None ->
                respond socket ~status:"416 Range Not Satisfiable"
                  ~headers:
                    [
                      ("Content-Range", Printf.sprintf "bytes */%d" size);
                      ("Content-Length", "0");
                    ]))
    | _ ->
        respond socket ~status:"404 Not Found"
          ~headers:[ ("Content-Length", "0") ]);
    serve ()
  in
  (* A player stops reading a range it no longer needs by closing the
     connection: that ends this one, and is no failure. *)
  match serve () with
  | () -> ()
  | exception (End_of_file | Eio.Io _ | Buf_read.Buffer_limit_exceeded) -> ()

let start ~sw ~net path =
  match
    Eio.Path.with_open_in path (fun file ->
        Optint.Int63.to_int (Eio.File.size file))
  with
  | exception Eio.Io (e, _) ->
      Error (`Share_unreadable (Fmt.str "%a" Eio.Exn.pp_err e))
  | size ->
      (* Served under a name of its own, which needs no escaping in a URL
         and keeps the extension a player may go by. *)
      let name =
        match Eio.Path.split path with
        | Some (_, base) ->
            "film" ^ String.lowercase_ascii (Filename.extension base)
        | None -> "film"
      in
      let listening =
        Eio.Net.listen ~sw ~backlog:8 ~reuse_addr:true net
          (`Tcp (Eio.Net.Ipaddr.V4.any, 0))
      in
      let port =
        match Eio.Net.listening_addr listening with
        | `Tcp (_, port) -> port
        | `Unix _ -> 0
      in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Eio.Net.run_server listening
            ~on_error:(fun (_ : exn) -> ())
            (fun socket (_ : Eio.Net.Sockaddr.stream) ->
              handle path ~name ~size socket));
      Ok
        (fun ip ->
          Printf.sprintf "http://%s:%d/%s" (Ipaddr.V4.to_string ip) port name)
