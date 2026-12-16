module Playlist = Films.Playlist
module Places = Films.Places
module Recent = Films.Recent

let strings = Alcotest.(list string)

let folder =
  [
    "Part 10.mkv";
    "notes.txt";
    "Part 2.MP4";
    "part 1.avi";
    "cover.jpg";
    "Extras";
    "Part 2b.webm";
  ]

let playlist current = Playlist.make ~folder:"/films" ~names:folder ~current
let names t = List.map Filename.basename (Playlist.films t)

let films_are_numbered_as_a_person_would () =
  Alcotest.check strings "in order"
    [ "part 1.avi"; "Part 2.MP4"; "Part 2b.webm"; "Part 10.mkv" ]
    (names (playlist "Part 10.mkv"))

let it_starts_at_the_film_opened () =
  let t = playlist "Part 2.MP4" in
  Alcotest.(check int) "position" 1 (Playlist.position t);
  Alcotest.(check string) "path" "/films/Part 2.MP4" (Playlist.current t)

let it_steps_and_stops_at_the_ends () =
  let first = playlist "part 1.avi" in
  Alcotest.(check bool)
    "nothing before the first" true
    (Option.is_none (Playlist.previous first));
  let last = playlist "Part 10.mkv" in
  Alcotest.(check bool)
    "nothing after the last" true
    (Option.is_none (Playlist.next last));
  match Playlist.next first with
  | None -> Alcotest.fail "no film after the first"
  | Some second ->
      Alcotest.(check string)
        "the second" "/films/Part 2.MP4" (Playlist.current second);
      Alcotest.(check bool)
        "back to the first" true
        (Option.fold ~none:false
           ~some:(fun t -> Playlist.position t = 0)
           (Playlist.previous second))

let a_film_not_listed_is_still_played () =
  let t = Playlist.make ~folder:"/films" ~names:[] ~current:"odd.bin" in
  Alcotest.check strings "alone" [ "/films/odd.bin" ] (Playlist.films t);
  Alcotest.(check bool)
    "go out of range" true
    (Option.is_none (Playlist.go t 3))

let films_are_known_by_extension () =
  List.iter
    (fun (name, film) ->
      Alcotest.(check bool) name film (Playlist.is_film name))
    [
      ("a.mkv", true);
      ("a.MKV", true);
      ("a.mp4", true);
      ("a.m4v", true);
      ("a.webm", true);
      ("a.avi", true);
      ("a.mov", true);
      ("a.ts", true);
      ("a.txt", false);
      ("mkv", false);
      ("a.srt", false);
    ]

let order_property =
  QCheck.Test.make ~name:"order is a total order agreeing with itself"
    QCheck.(pair string_printable string_printable)
    (fun (a, b) ->
      let ab = Playlist.order a b and ba = Playlist.order b a in
      Int.equal (Int.compare ab 0) (-Int.compare ba 0) && Playlist.order a a = 0)

let seconds n = Mtime.Span.(n * s)
let minutes n = Mtime.Span.(n * min)
let span = Alcotest.testable Mtime.Span.pp Mtime.Span.equal

let a_place_is_kept_and_found () =
  let t =
    Places.keep Places.empty "/a.mkv" ~position:(minutes 30)
      ~duration:(minutes 100)
  in
  Alcotest.(check (option span))
    "found"
    (Some (minutes 30))
    (Places.find t "/a.mkv");
  Alcotest.(check (option span)) "another" None (Places.find t "/b.mkv")

let near_the_ends_it_is_forgotten () =
  let kept =
    Places.keep Places.empty "/a.mkv" ~position:(minutes 30)
      ~duration:(minutes 100)
  in
  let at position =
    Places.find
      (Places.keep kept "/a.mkv" ~position ~duration:(minutes 100))
      "/a.mkv"
  in
  Alcotest.(check (option span)) "at the start" None (at (seconds 5));
  Alcotest.(check (option span))
    "at the end" None
    (at Mtime.Span.(add (minutes 99) (seconds 30)))

let the_oldest_are_forgotten () =
  let t =
    List.fold_left
      (fun t i ->
        Places.keep t
          (Printf.sprintf "/%d.mkv" i)
          ~position:(minutes 10) ~duration:(minutes 100))
      Places.empty
      (List.init (Places.most + 1) Fun.id)
  in
  Alcotest.(check (option span)) "first gone" None (Places.find t "/0.mkv");
  Alcotest.(check (option span))
    "last kept"
    (Some (minutes 10))
    (Places.find t (Printf.sprintf "/%d.mkv" Places.most))

let places_round_trip () =
  let t =
    Places.keep
      (Places.keep Places.empty "/a b\tc.mkv" ~position:(minutes 3)
         ~duration:(minutes 100))
      "/d.mkv" ~position:(seconds 61) ~duration:(minutes 100)
  in
  let back = Places.of_string (Places.to_string t) in
  Alcotest.(check (option span))
    "a"
    (Some (minutes 3))
    (Places.find back "/a b\tc.mkv");
  Alcotest.(check (option span))
    "d"
    (Some (seconds 61))
    (Places.find back "/d.mkv");
  Alcotest.(check (option span))
    "damaged lines left out" None
    (Places.find (Places.of_string "nonsense\n12x\t/e.mkv\n") "/e.mkv")

let recent_keeps_each_once_latest_first () =
  let recent = Recent.add "/b" (Recent.add "/a" (Recent.add "/b" [])) in
  Alcotest.check strings "order" [ "/b"; "/a" ] recent;
  let many =
    List.fold_left
      (fun r i -> Recent.add (string_of_int i) r)
      [] (List.init 20 Fun.id)
  in
  Alcotest.(check int) "at most" Recent.most (List.length many)

let () =
  Alcotest.run "films"
    [
      ( "playlist",
        [
          Alcotest.test_case "numbered" `Quick
            films_are_numbered_as_a_person_would;
          Alcotest.test_case "starts" `Quick it_starts_at_the_film_opened;
          Alcotest.test_case "steps" `Quick it_steps_and_stops_at_the_ends;
          Alcotest.test_case "unlisted" `Quick a_film_not_listed_is_still_played;
          Alcotest.test_case "extensions" `Quick films_are_known_by_extension;
          QCheck_alcotest.to_alcotest order_property;
        ] );
      ( "places",
        [
          Alcotest.test_case "kept" `Quick a_place_is_kept_and_found;
          Alcotest.test_case "ends" `Quick near_the_ends_it_is_forgotten;
          Alcotest.test_case "oldest" `Quick the_oldest_are_forgotten;
          Alcotest.test_case "round trip" `Quick places_round_trip;
        ] );
      ( "recent",
        [ Alcotest.test_case "once" `Quick recent_keeps_each_once_latest_first ]
      );
    ]
