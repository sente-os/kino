(* Kino's window used as a person would, with a player that only listens, and
   an AirPlay device that is none. *)

module Headless = Guitype.Headless
module Player = Media.Player
module Cast = Kino_screens.Cast
module Discovery = Airplay.Discovery
module Session = Airplay.Session
module Clock = Eio_mock.Clock.Mono

let s n = Mtime.Span.(n * s)
let ms n = Mtime.Span.(n * ms)
let seconds span = Mtime.Span.to_float_ns span /. 1e9

type world = {
  screen : Headless.t;
  clock : Clock.t;
  mutable now : Mtime.t;
  real : Eio.Time.Mono.ty Eio.Resource.t;  (** For what a thread reads. *)
  films : string;
  settings : string;
  done_ : string list ref;
      (** What the player and the device were asked, newest first. *)
  film : Player.progress ref;
  tracks : Player.tracks ref;
  events : Player.event Eio.Stream.t;
  devices : Discovery.device list ref;
  pairs : (string -> (Airplay.Pairing.keys, string) result) ref;
      (** What the device says to the PIN. *)
  session : (Session.state, string) result ref;  (** How the device is. *)
  obeys : (unit, string) result ref;  (** Its answer to what it is asked. *)
}

let idle : Player.progress =
  {
    state = Idle;
    paused = false;
    position = Mtime.Span.zero;
    duration = Mtime.Span.zero;
  }

let no_tracks : Player.tracks = { all = []; video = None; audio = None }

(* A pairing's keys, of which the device's is a point of the curve: its base. *)
let keys () =
  let secret = String.make 64 '1' and device_key = "58" ^ String.make 62 '6' in
  match
    Airplay.Pairing.keys_of_string
      (Printf.sprintf "id 6b\nsecret %s\ndevice-id 74\ndevice-key %s\n" secret
         device_key)
  with
  | Some keys -> keys
  | None -> Alcotest.fail "no keys"

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let write path text =
  Out_channel.with_open_bin path (fun file ->
      Out_channel.output_string file text)

let language_name = function
  | "eng" | "en" -> Some "English"
  | "rus" | "ru" -> Some "Russian"
  | _ -> None

let in_folders f =
  let folder = Filename.temp_dir "kino" "screens" in
  Fun.protect ~finally:(fun () -> remove folder) @@ fun () ->
  let within name =
    let path = Filename.concat folder name in
    Sys.mkdir path 0o755;
    path
  in
  f ~films:(within "films") ~settings:(within "settings")

let open_ env ~films ~settings ?(devices = []) f =
  let done_ = ref [] and events = Eio.Stream.create 8 in
  let note text = done_ := text :: !done_ in
  let film = ref idle and tracks = ref no_tracks in
  let player : Kino_screens.Main_window.player =
    {
      open_file =
        (fun path ->
          note ("open " ^ Filename.basename path);
          tracks := no_tracks;
          film := { idle with state = Opening });
      pause =
        (fun paused ->
          note (if paused then "pause" else "resume");
          film := { !film with paused });
      seek =
        (fun position ->
          note (Printf.sprintf "seek %g" (seconds position));
          film := { !film with position });
      set_volume = (fun v -> note (Printf.sprintf "volume %.2f" v));
      choose =
        (fun track ->
          note (Printf.sprintf "track %d" track.number);
          tracks := { !tracks with audio = Some track });
      progress = (fun () -> !film);
      tracks = (fun () -> !tracks);
      await = (fun () -> Eio.Stream.take events);
    }
  in
  let devices = ref devices in
  let pairs = ref (fun _pin -> Ok (keys ())) in
  let session = ref (Ok Session.Waiting) and obeys = ref (Ok ()) in
  let told text =
    note ("device: " ^ text);
    !obeys
  in
  let sender : Cast.sender =
    {
      find = (fun () -> !devices);
      pair =
        (fun d ~pin ->
          note ("pair " ^ d.name);
          !pairs (pin ()));
      play =
        (fun d _keys ~path ~start follow ->
          note
            (Printf.sprintf "play %s on %s from %g" (Filename.basename path)
               d.name (seconds start));
          let answer =
            follow
              {
                state = (fun () -> !session);
                pause = (fun () -> told "pause");
                resume = (fun () -> told "resume");
                seek = (fun at -> told (Printf.sprintf "seek %g" (seconds at)));
              }
          in
          note "device: over";
          answer);
    }
  in
  let clock = Clock.make () in
  Headless.run
    (Kino_screens.Main_window.make ~player ~language_name ~sender
       ~mono_clock:clock
       ~settings:Eio.Path.(Eio.Stdenv.fs env / settings))
    (fun screen ->
      f
        {
          screen;
          clock;
          now = Mtime.of_uint64_ns 0L;
          real = (Eio.Stdenv.mono_clock env :> _ Eio.Resource.t);
          films;
          settings;
          done_;
          film;
          tracks;
          events;
          devices;
          pairs;
          session;
          obeys;
        })

let test ?devices name f =
  Alcotest.test_case name `Quick (fun () ->
      Eio_main.run @@ fun env ->
      in_folders @@ fun ~films ~settings ->
      open_ env ~films ~settings ?devices f)

(* What is seen and done. *)

let contains text part =
  let n = String.length part in
  let rec from i =
    i + n <= String.length text
    && (String.equal (String.sub text i n) part || from (i + 1))
  in
  from 0

(* Subtitles and keys are read on threads, so what is looked for may take a
   while: two seconds at the most. *)
let until t ready =
  let rec go tries =
    Headless.settle t.screen;
    if (not (ready ())) && tries > 0 then (
      Eio.Time.Mono.sleep_span t.real (ms 2);
      go (tries - 1))
  in
  go 1000

let seen t text = contains (Headless.screen t.screen) text

let shows t text =
  until t (fun () -> seen t text);
  if not (seen t text) then
    Alcotest.failf "no %S on:\n%s" text (Headless.screen t.screen)

let hides t text =
  until t (fun () -> not (seen t text));
  if seen t text then
    Alcotest.failf "%S is on:\n%s" text (Headless.screen t.screen)

(* What was done since this was last asked, in its order. *)
let did t expected =
  until t (fun () -> List.compare_lengths !(t.done_) expected >= 0);
  Alcotest.(check (list string)) "done" expected (List.rev !(t.done_));
  t.done_ := []

(* Lets the clock go on, a tick of the window's at a time. *)
let pass t span =
  let step = ms 250 in
  let rec go left =
    if Mtime.Span.compare left Mtime.Span.zero > 0 then (
      t.now <- Option.value (Mtime.add_span t.now step) ~default:Mtime.max_stamp;
      Clock.set_time t.clock t.now;
      Headless.settle t.screen;
      go (Mtime.Span.abs_diff left step))
  in
  go span

(* The film comes to this, and the player says so. *)
let becomes t progress =
  t.film := progress;
  Eio.Stream.add t.events (Player.Changed progress);
  Headless.settle t.screen

let pixels ~width ~height = String.make (width * height * 4) '\000'

let picture t =
  Eio.Stream.add t.events
    (Player.Picture
       { width = 4; height = 2; pixels = pixels ~width:4 ~height:2 });
  Headless.settle t.screen

let at t position = becomes t { !(t.film) with position }

let opens t name =
  let path = Filename.concat t.films name in
  Headless.press t.screen "Open…";
  Headless.choose_files t.screen [ path ]

let minutes n = s (n * 60)

(* A film of a hundred minutes, ten seconds and a minute into it. *)
let plays ?(tracks = no_tracks) t name =
  opens t name;
  t.tracks := tracks;
  becomes t
    { state = Playing; paused = false; position = s 70; duration = minutes 100 };
  picture t;
  did t [ "open " ^ name ]

(* The bar of the canvas, 320 by 180 pixels here, where each part of it is seen:
   the row of buttons, then the film's track. *)
let point t what (x, y) = Headless.point_at t.screen what ~x ~y

let press t where =
  point t Pressed where;
  point t Released where

let back = (132., 134.)
let toggle = (160., 134.)
let forward = (188., 134.)
let speaker = (27., 134.)
let sound part = (39. +. (47. *. part), 134.)
let film part = (62. +. (196. *. part), 153.)
let nowhere = (160., 60.)
let bar = "1:40:00"

(* Films. *)

let empty =
  test "with no film it says how to open one" (fun t ->
      shows t {|window "Kino"|};
      shows t "Drop a film here, or open one from the File menu.";
      shows t {|item "Play" disabled|};
      shows t {|item "Back 10 seconds" disabled|};
      shows t {|item "AirPlay…" disabled|};
      shows t {|submenu "Subtitles" disabled|};
      Headless.key t.screen (Char ' ');
      did t [];
      Headless.press t.screen "Open…";
      shows t {|panel "Open film" of "Kino"|};
      Headless.choose_files t.screen [];
      hides t "panel";
      shows t {|window "Kino"|};
      did t [])

let a_film =
  test "a film is opened, and its picture takes the words' place" (fun t ->
      opens t "Big Film.mkv";
      did t [ "open Big Film.mkv" ];
      shows t "window \"Big Film \u{2013} Kino\"";
      shows t "Big Film Opening…";
      becomes t { idle with state = Playing; duration = minutes 100 };
      shows t "Big Film It has sound alone.";
      shows t bar;
      picture t;
      hides t "It has sound alone.";
      shows t {|item "Pause"|})

let fails =
  test "a film that cannot be played says why, until another is" (fun t ->
      opens t "broken.avi";
      becomes t { idle with state = Failed "No decoder for it." };
      shows t "It cannot be played No decoder for it.";
      hides t "Opening";
      did t [ "open broken.avi" ];
      plays t "good.mkv";
      hides t "It cannot be played")

(* What the screen as text leaves out: the picture itself. *)
let fits =
  Alcotest.test_case "the picture is drawn whole, in its proportions" `Quick
    (fun () ->
      let picture =
        Guitype.Picture.make ~width:4 ~height:2 (pixels ~width:4 ~height:2)
      in
      let drawn ~width ~height =
        Kino_screens.Screen.draw ~shown:(Picture picture) ~bar:None ~said:[]
          {
            width;
            height;
            em = 10.;
            read = (fun ?height:_ _ -> None);
            seen =
              (fun () ->
                { left = 0.; top = 0.; right = width; bottom = height });
          }
        |> List.find_map (function
          | Guitype.Drawing.Shape (Pixels (p, { left; top; right; bottom }))
            when p.id = picture.id ->
              Some [ left; top; right; bottom ]
          | Shape _ | Area _ -> None)
      in
      let frame = Alcotest.(option (list (float 0.))) in
      Alcotest.check frame "in a tall window"
        (Some [ 0.; 100.; 400.; 300. ])
        (drawn ~width:399. ~height:399.);
      Alcotest.check frame "in a wide one"
        (Some [ 200.; 0.; 600.; 200. ])
        (drawn ~width:799. ~height:199.))

(* Playing. *)

let pauses =
  test "it pauses and goes on, by the keys, the menu and the bar" (fun t ->
      plays t "Film.mkv";
      Headless.key t.screen (Char ' ');
      did t [ "pause" ];
      shows t {|item "Play"|};
      Headless.press t.screen "Play";
      did t [ "resume" ];
      press t toggle;
      did t [ "pause" ];
      press t toggle;
      did t [ "resume" ];
      shows t {|item "Pause"|})

let moves =
  test "it moves ten seconds at a time, and no further than its start" (fun t ->
      plays t "Film.mkv";
      Headless.key t.screen Right;
      did t [ "seek 80" ];
      shows t "01:20";
      Headless.key t.screen Left;
      Headless.press t.screen "Back 10 seconds";
      Headless.press t.screen "Forward 10 seconds";
      did t [ "seek 70"; "seek 60"; "seek 70" ];
      press t back;
      press t forward;
      did t [ "seek 60"; "seek 70" ];
      at t (s 4);
      Headless.key t.screen Left;
      did t [ "seek 0" ])

let moves_anywhere =
  test "its track is pressed and dragged to a place" (fun t ->
      plays t "Film.mkv";
      point t Pressed (film 0.5);
      did t [ "seek 3000" ];
      shows t "50:00";
      point t Dragged (film 0.25);
      point t Dragged (film 2.);
      point t Released (film 2.);
      did t [ "seek 1500"; "seek 6000" ];
      point t Pressed nowhere;
      point t Dragged (film 0.5);
      did t [])

let ends =
  test "once over, it plays again from its start" (fun t ->
      plays t "Film.mkv";
      becomes t { !(t.film) with state = Ended; position = minutes 100 };
      shows t {|item "Play"|};
      Headless.key t.screen (Char ' ');
      did t [ "seek 0" ])

let follows =
  test "the clock goes on as the film does" (fun t ->
      plays t "Film.mkv";
      shows t "01:10";
      t.film := { !(t.film) with position = s 72 };
      pass t (ms 250);
      shows t "01:12")

let hides_bar =
  test "the bar goes while the film plays, and comes with the pointer" (fun t ->
      plays t "Film.mkv";
      pass t (ms 2250);
      shows t bar;
      pass t (ms 250);
      hides t bar;
      point t Pressed nowhere;
      shows t bar;
      did t [];
      pass t (ms 1500);
      Headless.key t.screen Right;
      pass t (ms 1500);
      shows t bar;
      pass t (s 1);
      hides t bar;
      Headless.key t.screen (Char ' ');
      pass t (s 10);
      shows t bar)

let sounds =
  test "the sound is turned up, down and off, and back to where it was"
    (fun t ->
      plays t "Film.mkv";
      Headless.key t.screen Up;
      Headless.key t.screen Down;
      Headless.key t.screen Down;
      did t [ "volume 1.00"; "volume 0.90"; "volume 0.80" ];
      Headless.key t.screen (Char 'm');
      Headless.press t.screen "Mute";
      press t speaker;
      press t speaker;
      did t [ "volume 0.00"; "volume 0.80"; "volume 0.00"; "volume 0.80" ];
      press t (sound 0.5);
      point t (Scrolled 2.) nowhere;
      point t (Scrolled (-40.)) nowhere;
      did t [ "volume 0.50"; "volume 0.40"; "volume 1.00" ])

(* The window's other shapes. *)

let whole_window = {|window "Kino"|}

let full_screen =
  test "it fills the screen, and Escape brings it back" (fun t ->
      plays t "Film.mkv";
      hides t whole_window;
      Headless.key t.screen (Char 'f');
      shows t whole_window;
      shows t "Kino On the full screen.";
      shows t bar;
      Headless.shortcut t.screen "Escape";
      hides t whole_window;
      hides t "On the full screen.";
      point t Double_pressed nowhere;
      shows t whole_window;
      Headless.close t.screen "Kino";
      hides t whole_window;
      Headless.press t.screen "Full screen";
      shows t whole_window;
      Headless.press t.screen "Full screen";
      hides t whole_window;
      did t [])

let classic =
  test "the classic controls are under the picture, and stop it too" (fun t ->
      hides t {|button "Stop"|};
      Headless.press t.screen "Classic";
      shows t {|button "Stop"|};
      shows t "slider \"0\" disabled";
      plays t "Film.mkv";
      shows t {|label "01:10 / 1:40:00"|};
      Headless.slide t.screen 0.5;
      did t [ "seek 3000" ];
      shows t {|label "50:00 / 1:40:00"|};
      Headless.press t.screen "Stop";
      did t [ "pause"; "seek 0" ];
      shows t {|label "00:00 / 1:40:00"|};
      Headless.press t.screen "Floating";
      hides t {|button "Stop"|};
      shows t bar)

(* Tracks and subtitles. *)

let track number kind ?language ?title () : Player.track =
  { number; kind; language; title }

let tracks =
  test "its audio is chosen by language, and by title where two share it"
    (fun t ->
      let english = track 1 Audio ~language:"eng" ~title:"English" () in
      plays t "Film.mkv"
        ~tracks:
          {
            all =
              [
                track 0 Video ();
                english;
                track 2 Audio ~language:"eng" ~title:"Commentary" ();
                track 3 Audio ();
              ];
            video = None;
            audio = Some english;
          };
      shows t {|submenu "Video track" disabled|};
      shows t "> English\n";
      shows t "- English \u{2013} Commentary\n";
      shows t "- Track 3\n";
      Headless.select t.screen "English \u{2013} Commentary";
      did t [ "track 2" ];
      shows t "> English \u{2013} Commentary\n";
      shows t "- English\n")

let copy t name ~as_ =
  write
    (Filename.concat t.films as_)
    (In_channel.with_open_bin ("subtitles/" ^ name) In_channel.input_all)

let beside =
  test "subtitles beside the film are chosen, shown in time and turned off"
    (fun t ->
      copy t "en.srt" ~as_:"Film.en.srt";
      copy t "ru.ass" ~as_:"Film.ru.forced.ass";
      copy t "en.srt" ~as_:"Other.en.srt";
      plays t "Film.avi";
      shows t "> Off\n";
      shows t "- English\n";
      shows t "- Russian \u{2013} forced\n";
      at t (s 1);
      hides t "Hello";
      Headless.select t.screen "English";
      shows t "> English\n";
      shows t "Hello there";
      at t (ms 1750);
      hides t "Hello";
      t.film := { !(t.film) with position = ms 2500 };
      pass t (ms 250);
      shows t "Two";
      Headless.select t.screen "Off";
      hides t "Two")

let inside =
  test "a film that marks its subtitles shows them, and the next has its own"
    (fun t ->
      copy t "film.mkv" ~as_:"Film.mkv";
      plays t "Film.mkv";
      shows t "- English \u{2013} Full\n";
      at t (s 1);
      shows t "> Russian \u{2013} Полные\n";
      shows t "Привет";
      press t (269., 134.);
      shows t "asked menu";
      Headless.press t.screen "Off";
      hides t "Привет";
      plays t "Next.mkv";
      hides t "Полные";
      shows t {|submenu "Subtitles" disabled|})

(* AirPlay, as far as the window goes. *)

let device ?(plays_video = true) name : Discovery.device =
  {
    name;
    address = Ipaddr.V4.localhost;
    port = 7000;
    model = None;
    plays_video;
  }

let tv = device "Living Room"
let there = {|Film Playing on Living Room.|}

let playing_there ?(paused = false) position =
  Ok (Session.Playing { position; duration = minutes 100; paused })

(* Plays the film on the device, which is paired with. *)
let casts t =
  plays t "Film.mkv";
  Headless.press t.screen "AirPlay…";
  shows t "asked menu";
  Headless.press t.screen "Living Room";
  shows t "Film Type the PIN Living Room shows.";
  Headless.edit t.screen ~label:"PIN:" " 1234 ";
  Headless.press t.screen "Pair";
  did t [ "pause"; "pair Living Room"; "play Film.mkv on Living Room from 70" ];
  shows t "Film Connecting to Living Room…";
  hides t {|window "AirPlay"|};
  t.session := playing_there (s 71);
  pass t (s 1);
  shows t there

let finds =
  test "only a device that plays films is offered, once it answers"
    ~devices:[ device "Kitchen" ~plays_video:false ]
    (fun t ->
      plays t "Film.mkv";
      shows t {|item "AirPlay…" disabled|};
      t.devices := [ device "Kitchen" ~plays_video:false; tv ];
      pass t (s 30);
      hides t {|item "AirPlay…" disabled|};
      Headless.press t.screen "AirPlay…";
      shows t "- Living Room";
      hides t "Kitchen")

let is_remote =
  test "while a device plays it, the window is its remote" ~devices:[ tv ]
    (fun t ->
      (t.pairs :=
         fun pin ->
           Alcotest.(check string) "the PIN" "1234" pin;
           Ok (keys ()));
      casts t;
      shows t "01:11";
      Headless.key t.screen (Char ' ');
      did t [ "device: pause" ];
      t.session := playing_there ~paused:true (s 71);
      pass t (s 1);
      shows t {|item "Play"|};
      Headless.key t.screen (Char ' ');
      Headless.key t.screen Right;
      did t [ "device: resume"; "device: seek 81" ];
      t.session := playing_there (s 500);
      pass t (s 1);
      press t (269., 134.);
      Headless.press t.screen "This computer";
      did t [ "device: over"; "seek 500" ];
      hides t there)

let pairs_once =
  Alcotest.test_case "a device is paired with once" `Quick (fun () ->
      Eio_main.run @@ fun env ->
      in_folders @@ fun ~films ~settings ->
      open_ env ~films ~settings ~devices:[ tv ] casts;
      open_ env ~films ~settings ~devices:[ tv ] @@ fun t ->
      plays t "Film.mkv";
      Headless.press t.screen "AirPlay…";
      Headless.press t.screen "Living Room";
      did t [ "pause"; "play Film.mkv on Living Room from 70" ];
      let key =
        List.fold_left Filename.concat t.settings
          [ "Kino"; "AirPlay"; "Living Room" ]
      in
      Alcotest.(check int)
        "the keys are the person's alone" 0o600
        ((Unix.stat key).st_perm land 0o777))

let no_pin =
  test "no PIN is no failure, and a wrong one is told" ~devices:[ tv ] (fun t ->
      (t.pairs := fun _pin -> Error "The PIN is wrong.");
      plays t "Film.mkv";
      let asks () =
        Headless.press t.screen "AirPlay…";
        Headless.press t.screen "Living Room";
        shows t {|window "AirPlay"|};
        shows t {|button "Pair" disabled|}
      in
      asks ();
      Headless.press t.screen "Cancel";
      hides t {|window "AirPlay"|};
      hides t "alert";
      asks ();
      Headless.edit t.screen ~label:"PIN:" "1";
      Headless.press t.screen "Pair";
      shows t "The film could not be played there. The PIN is wrong.";
      Headless.press t.screen "OK";
      hides t "alert";
      did t [ "pause"; "pair Living Room"; "pause"; "pair Living Room" ];
      shows t bar)

let is_lost =
  test "a device that stops answering, or never starts, is told of"
    ~devices:[ tv ] (fun t ->
      casts t;
      t.session := Error "The connection was closed.";
      pass t (s 1);
      shows t "The film could not be played there. The connection was closed.";
      Headless.press t.screen "OK";
      hides t there;
      did t [ "device: over" ];
      t.session := Ok Waiting;
      Headless.press t.screen "AirPlay…";
      Headless.press t.screen "Living Room";
      did t [ "pause"; "play Film.mkv on Living Room from 70" ];
      pass t (s 30);
      hides t "alert";
      pass t (s 1);
      shows t "It did not start playing.")

let refuses =
  test "a device that refuses what it is asked is told of" ~devices:[ tv ]
    (fun t ->
      casts t;
      t.obeys := Error "The device refused.";
      Headless.key t.screen (Char ' ');
      did t [ "device: pause"; "device: over" ];
      shows t "The film could not be played there. The device refused.")

(* A film takes up where it was left. *)
let left_off =
  test "a film starts again where it was left" (fun t ->
      let leaves position = becomes t { !(t.film) with position } in
      plays t "Film.mkv";
      leaves (minutes 40);
      plays t "Other.mkv";
      (* Near its start there is nothing to come back to, *)
      leaves (s 10);
      opens t "Film.mkv";
      did t [ "open Film.mkv" ];
      let playing =
        { !(t.film) with state = Playing; duration = minutes 100 }
      in
      becomes t playing;
      did t [ "seek 2400" ];
      (* once, so that what the person does next stands, *)
      becomes t playing;
      did t [];
      (* nor near its end. *)
      leaves (minutes 98);
      plays t "Other.mkv";
      plays t "Film.mkv")

let keys_not_kept =
  test "keys that cannot be kept do not end the program" ~devices:[ tv ]
    (fun t ->
      write (Filename.concat t.settings "Kino") "a file in its way";
      casts t)

let another_film =
  test "another film opened is played here, and the device stops"
    ~devices:[ tv ] (fun t ->
      casts t;
      t.session := playing_there (s 500);
      pass t (s 1);
      opens t "Other.mkv";
      becomes t { !(t.film) with state = Playing };
      pass t (s 2);
      did t [ "open Other.mkv"; "device: over" ];
      hides t "Playing on Living Room.")

let another_film_asking =
  test "another film opened as the PIN is asked takes its place" ~devices:[ tv ]
    (fun t ->
      plays t "Film.mkv";
      Headless.press t.screen "AirPlay…";
      Headless.press t.screen "Living Room";
      did t [ "pause"; "pair Living Room" ];
      plays t "Other.mkv";
      hides t {|window "AirPlay"|};
      hides t "alert")

let slow_to_open =
  test "the bar goes though the film was slow to open" (fun t ->
      opens t "Film.mkv";
      pass t (s 3);
      becomes t
        {
          state = Playing;
          paused = false;
          position = s 1;
          duration = minutes 100;
        };
      picture t;
      shows t bar;
      pass t (s 3);
      hides t bar)

let played_asking =
  test "played while the PIN is asked, it does not go on here too"
    ~devices:[ tv ] (fun t ->
      plays t "Film.mkv";
      Headless.press t.screen "AirPlay…";
      Headless.press t.screen "Living Room";
      shows t {|window "AirPlay"|};
      Headless.key t.screen (Char ' ');
      becomes t { !(t.film) with paused = false };
      Headless.edit t.screen ~label:"PIN:" "1";
      Headless.press t.screen "Pair";
      t.session := playing_there (s 71);
      pass t (s 2);
      Alcotest.(check bool) "paused here" true !(t.film).paused)

let second_device =
  test "a second device is not asked while the first asks its PIN"
    ~devices:[ tv; { tv with name = "Bedroom"; port = 7001 } ]
    (fun t ->
      plays t "Film.mkv";
      Headless.press t.screen "AirPlay…";
      Headless.press t.screen "Living Room";
      shows t {|window "AirPlay"|};
      Headless.press t.screen "AirPlay…";
      hides t "- Bedroom";
      did t [ "pause"; "pair Living Room" ])

let no_length =
  test "where a film does not say its length, its track does not restart it"
    (fun t ->
      plays t "Film.mkv";
      becomes t { !(t.film) with duration = Mtime.Span.zero };
      press t (film 0.5);
      did t [])

let unread =
  test "subtitles that cannot be read are told of" (fun t ->
      let path = Filename.concat t.films "Film.en.srt" in
      write path "1\n00:00:01,000 --> 00:00:02,000\nHello\n";
      plays t "Film.avi";
      shows t "- English\n";
      Sys.remove path;
      Headless.select t.screen "English";
      shows t "The subtitles could not be read. ";
      Headless.press t.screen "OK";
      shows t "> Off\n")

let retried =
  test "Play on a film that failed tries again" (fun t ->
      opens t "Film.mkv";
      becomes t { idle with state = Failed "No." };
      did t [ "open Film.mkv" ];
      Headless.press t.screen "Play";
      did t [ "open Film.mkv" ];
      shows t "Film Opening…")

let () =
  Alcotest.run "screens"
    [
      ("films", [ empty; a_film; fails; retried; left_off; fits ]);
      ( "playing",
        [
          pauses;
          moves;
          moves_anywhere;
          ends;
          follows;
          hides_bar;
          slow_to_open;
          no_length;
          sounds;
        ] );
      ("window", [ full_screen; classic ]);
      ("tracks", [ tracks; beside; unread; inside ]);
      ( "airplay",
        [
          finds;
          is_remote;
          pairs_once;
          no_pin;
          is_lost;
          refuses;
          keys_not_kept;
          another_film;
          another_film_asking;
          played_asking;
          second_device;
        ] );
    ]
