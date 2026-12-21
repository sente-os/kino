(* The program: films, on this computer. *)

open Guitype
module Player = Media.Player
module Session = Airplay.Session
module Cast = Kino_screens.Cast

let signature = "application/x-vnd.sente-kino"
let said result = Result.map_error Session.error_to_string result

let sender ~net ~mono_clock ~fs : Cast.sender =
  {
    find = (fun () -> Airplay.Discovery.find ~net ~mono_clock ());
    pair = (fun device ~pin -> said (Session.pair ~net ~mono_clock device ~pin));
    play =
      (fun device keys ~path ~start follow ->
        Eio.Switch.run @@ fun sw ->
        match Share.start ~sw ~net Eio.Path.(fs / path) with
        | Error (`Share_unreadable why) -> Error why
        | Ok url ->
            Session.play ~net ~mono_clock ~now:Ptime_clock.now device keys ~url
              ~start (fun session ->
                follow
                  {
                    state = (fun () -> said (Session.state session));
                    pause = (fun () -> said (Session.pause session));
                    resume = (fun () -> said (Session.resume session));
                    seek = (fun span -> said (Session.seek session span));
                  })
            |> said |> Result.join);
  }

let system_folder which =
  match Files.folder which with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

let () =
  Log.setup ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env and fs = Eio.Stdenv.fs env in
  App.main ~id:signature
    ~about:
      {
        name = "Kino";
        version = Version.number;
        description = "Plays films and other video files.";
        maker = "Sente";
        since = 2026;
      } (fun () ->
      Mirage_crypto_rng_unix.use_default ();
      let player = Player.create ~sw in
      (* Stopped with the window, while the Media Kit its sound plays on is
         still there: the switch ends only after it is gone. *)
      Reactive.on_cleanup (fun () -> Player.stop player);
      Kino_screens.Main_window.make
        ~player:
          {
            open_file = Player.open_file player;
            pause = Player.pause player;
            seek = Player.seek player;
            set_volume = Player.set_volume player;
            choose = Player.choose player;
            progress = (fun () -> Player.progress player);
            tracks = (fun () -> Player.tracks player);
            await = (fun () -> Player.await player);
          }
        ~language_name:Media.Language.name
        ~sender:(sender ~net:(Eio.Stdenv.net env) ~mono_clock ~fs)
        ~mono_clock
        ~settings:Eio.Path.(fs / system_folder Settings)
        ())
