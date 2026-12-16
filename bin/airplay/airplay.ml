(* Tries AirPlay from a terminal: finds devices, pairs with one, and plays a
   film on it, as Kino's window will. *)

module A = Airplay

let usage =
  "usage: airplay find\n\
  \       airplay pair <device>\n\
  \       airplay play <device> <film>"

(* Haiku keeps settings in ~/config/settings; elsewhere, ~/.config. *)
let keys_folder env =
  let home = Eio.Path.(Eio.Stdenv.fs env / Sys.getenv "HOME") in
  let haiku = Eio.Path.(home / "config" / "settings") in
  if Eio.Path.is_directory haiku then Eio.Path.(haiku / "Kino" / "AirPlay")
  else Eio.Path.(home / ".config" / "kino" / "airplay")

let find env =
  A.Discovery.find ~net:(Eio.Stdenv.net env)
    ~mono_clock:(Eio.Stdenv.mono_clock env)
    ()

let device env name =
  match
    List.find_opt
      (fun (d : A.Discovery.device) -> String.equal d.name name)
      (find env)
  with
  | Some d -> Ok d
  | None -> Error (Printf.sprintf "no AirPlay device called %S answered" name)

let print_device (d : A.Discovery.device) =
  Printf.printf "%-24s %-16s %s%s\n" d.name
    (Ipaddr.V4.to_string d.address)
    (Option.value ~default:"" d.model)
    (if d.plays_video then "" else "  (sound only)")

let pair env name =
  match device env name with
  | Error e -> Error e
  | Ok d -> (
      let pin () =
        print_string "The PIN on the screen: ";
        flush stdout;
        String.trim (In_channel.input_line stdin |> Option.value ~default:"")
      in
      match
        A.Session.pair ~net:(Eio.Stdenv.net env)
          ~mono_clock:(Eio.Stdenv.mono_clock env)
          d ~pin
      with
      | Error e -> Error (A.Session.error_to_string e)
      | Ok keys ->
          let folder = keys_folder env in
          Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 folder;
          Eio.Path.save ~create:(`Or_truncate 0o600)
            Eio.Path.(folder / name)
            (A.Pairing.keys_to_string keys);
          Printf.printf "Paired with %s.\n" name;
          Ok ())

let seconds span =
  Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns span) 1_000_000_000L)

let clock span =
  let s = seconds span in
  Printf.sprintf "%d:%02d:%02d" (s / 3600) (s / 60 mod 60) (s mod 60)

let play env name film =
  match device env name with
  | Error e -> Error e
  | Ok d -> (
      match Eio.Path.load Eio.Path.(keys_folder env / name) with
      | exception Eio.Io _ ->
          Error
            (Printf.sprintf "not paired with %s: run airplay pair first" name)
      | text -> (
          match A.Pairing.keys_of_string text with
          | None -> Error "the keys file is damaged: pair again"
          | Some keys -> (
              Eio.Switch.run @@ fun sw ->
              let film = Eio.Path.(Eio.Stdenv.fs env / film) in
              match Share.start ~sw ~net:(Eio.Stdenv.net env) film with
              | Error (`Share_unreadable why) -> Error why
              | Ok url -> (
                  let mono_clock = Eio.Stdenv.mono_clock env in
                  let watch session =
                    (* Waits for the film to start, then follows it to its end. *)
                    let rec follow ~started ~patience =
                      Eio.Time.Mono.sleep_span mono_clock Mtime.Span.(1 * s);
                      match A.Session.state session with
                      | Error e -> Error (A.Session.error_to_string e)
                      | Ok (Failed why) ->
                          Error ("the device could not play it: " ^ why)
                      | Ok (Playing { position; duration; paused }) ->
                          Printf.printf "\r%s / %s%s   %!" (clock position)
                            (clock duration)
                            (if paused then " (paused)" else "");
                          follow ~started:true ~patience
                      | Ok Waiting when started ->
                          print_newline ();
                          Ok ()
                      | Ok Waiting when patience > 0 ->
                          follow ~started ~patience:(patience - 1)
                      | Ok Waiting -> Error "the film did not start"
                    in
                    follow ~started:false ~patience:15
                  in
                  Printf.printf "Playing on %s; Ctrl-C stops.\n%!" name;
                  match
                    A.Session.play ~net:(Eio.Stdenv.net env) ~mono_clock
                      ~now:Ptime_clock.now d keys ~url watch
                  with
                  | Error e -> Error (A.Session.error_to_string e)
                  | Ok result -> result))))

let () =
  Eio_main.run @@ fun env ->
  Mirage_crypto_rng_unix.use_default ();
  let result =
    match Array.to_list Sys.argv with
    | [ _; "find" ] ->
        List.iter print_device (find env);
        Ok ()
    | [ _; "pair"; name ] -> pair env name
    | [ _; "play"; name; film ] -> play env name film
    | _ -> Error usage
  in
  match result with
  | Ok () -> ()
  | Error message ->
      prerr_endline message;
      exit 1
