module Beside = Subtitles.Beside
module Cues = Subtitles.Cues
module Encoding = Subtitles.Encoding
module Matroska = Subtitles.Matroska
module Mp4 = Subtitles.Mp4
module Source = Subtitles.Source
module Text = Subtitles.Text
module Track = Subtitles.Track

let ms n = Mtime.Span.(n * ms)
let span = Alcotest.testable Mtime.Span.pp Mtime.Span.equal

let file name =
  In_channel.with_open_bin ("subtitles/" ^ name) In_channel.input_all

let plain cues = List.map (fun (c : Cues.cue) -> Text.to_string c.text) cues

let timing cues =
  List.map (fun (c : Cues.cue) -> (c.start, c.stop, Text.to_string c.text)) cues

let timings = Alcotest.(list (triple span span string))

(* Source *)

let reads_are_the_bytes_asked_for =
  QCheck_alcotest.to_alcotest
    (QCheck.Test.make ~name:"a read is the bytes there" ~count:500
       QCheck.(
         triple
           (string_size Gen.(0 -- 20_000))
           (int_range (-10) 25_000) (int_range (-10) 6_000))
       (fun (s, at, len) ->
         let source = Source.of_string s in
         (* Twice, so that the second may come from the window. *)
         let first = Source.read source ~at ~len in
         let again = Source.read source ~at ~len in
         let n = String.length s in
         let expected =
           if at < 0 || at >= n || len <= 0 then ""
           else String.sub s at (Int.min len (n - at))
         in
         String.equal first expected && String.equal again expected))

let reads_outside_are_empty () =
  let source = Source.of_string "abc" in
  Alcotest.(check string) "before" "" (Source.read source ~at:(-1) ~len:2);
  Alcotest.(check string) "after" "" (Source.read source ~at:3 ~len:2);
  Alcotest.(check string) "at the end" "c" (Source.read source ~at:2 ~len:5)

let near_reads_are_fetched_once () =
  let fetched = ref 0 in
  let s = String.init 10_000 (fun i -> Char.chr (i mod 256)) in
  let source =
    Source.make ~length:(String.length s) (fun ~at ~len ->
        incr fetched;
        String.sub s at (Int.min len (String.length s - at)))
  in
  List.iter
    (fun at -> ignore (Source.read source ~at ~len:12 : string))
    [ 100; 120; 400; 1000; 2000 ];
  Alcotest.(check int) "one fetch" 1 !fetched

(* Text *)

let run ?(italic = false) ?(bold = false) text : Text.run =
  { text; italic; bold }

let runs =
  Alcotest.(
    list
      (list
         (of_pp (fun f (r : Text.run) ->
              Format.fprintf f "%S%s%s" r.text
                (if r.italic then "/i" else "")
                (if r.bold then "/b" else "")))))

let markup_keeps_italic_and_bold () =
  Alcotest.check runs "styled"
    [
      [ run "Hello "; run ~italic:true "there"; run "." ];
      [ run ~bold:true "Two" ];
    ]
    (Text.of_markup "Hello <i>there</i>.\n<b>Two</b>")

let markup_drops_other_tags_and_reads_entities () =
  Alcotest.(check string)
    "plain" "Tom & Jerry <3\nsaid: hi"
    (Text.to_string
       (Text.of_markup
          "<font color=\"#ffff00\">Tom &amp; Jerry &lt;3</font>\n\
           <v Bob><c.loud>said:</c>&nbsp;hi</v>"))

let markup_reads_overrides_too () =
  Alcotest.check runs "as ASS"
    [ [ run ~italic:true "Up here" ] ]
    (Text.of_markup "{\\an8}{\\i1}Up here{\\i0}")

let markup_drops_empty_lines_and_spaces_round_them () =
  Alcotest.check runs "trimmed"
    [ [ run "One" ]; [ run "Two" ] ]
    (Text.of_markup "  One \r\n\n<i> </i>\n Two")

let ass_reads_its_breaks_and_overrides () =
  Alcotest.check runs "styled"
    [
      [ run "Hi, "; run ~italic:true "world"; run "!" ];
      [ run ~bold:true "Second line" ];
    ]
    (Text.of_ass "Hi, {\\i1}world{\\i0}!\\N{\\b700}Second\\hline")

let ass_leaves_out_drawings_and_lookalikes () =
  Alcotest.check runs "plain"
    [ [ run "Shown" ] ]
    (Text.of_ass "{\\p1}m 0 0 l 10 10{\\p0}{\\bord2\\blur1\\pos(1,2)}Shown")

(* Cues *)

let cue start stop text : Cues.cue =
  { start = ms start; stop = ms stop; text = Text.of_markup text }

let cues_are_shown_from_start_until_stop () =
  let t = Cues.of_list [ cue 2000 3000 "B"; cue 1000 2000 "A" ] in
  let at n = plain (Cues.at t (ms n)) in
  Alcotest.(check (list string)) "before" [] (at 999);
  Alcotest.(check (list string)) "at its start" [ "A" ] (at 1000);
  Alcotest.(check (list string)) "at its stop, the next" [ "B" ] (at 2000);
  Alcotest.(check (list string)) "after" [] (at 3000)

let overlapping_cues_are_shown_together () =
  let t =
    Cues.of_list
      [ cue 0 10_000 "Long"; cue 2000 3000 "Short"; cue 4000 5000 "Later" ]
  in
  Alcotest.(check (list string))
    "both, the first first" [ "Long"; "Short" ]
    (plain (Cues.at t (ms 2500)));
  Alcotest.(check (list string))
    "the long one alone" [ "Long" ]
    (plain (Cues.at t (ms 3500)))

let cues_that_say_nothing_or_go_back_are_left_out () =
  let t =
    Cues.of_list [ cue 2000 1000 "Back"; cue 1000 1000 "Nothing"; cue 0 500 "" ]
  in
  Alcotest.(check int) "none" 0 (Cues.count t);
  Alcotest.(check int) "added" 1 (Cues.count (Cues.add t [ cue 0 1 "x" ]))

(* Encoding *)

let utf_8_is_kept_without_its_mark () =
  Alcotest.(check string)
    "plain" "Привет"
    (Encoding.to_utf_8 "\xEF\xBB\xBFПривет")

let utf_16_is_read_by_its_mark () =
  Alcotest.(check string)
    "little" "Hé"
    (Encoding.to_utf_8 "\xFF\xFEH\x00\xE9\x00");
  Alcotest.(check string) "big" "Hé" (Encoding.to_utf_8 "\xFE\xFF\x00H\x00\xE9")

let cyrillic_is_windows_1251 () =
  (* "Привет, мир" in Windows-1251. *)
  Alcotest.(check string)
    "Russian" "Привет, мир"
    (Encoding.to_utf_8 "\xCF\xF0\xE8\xE2\xE5\xF2, \xEC\xE8\xF0");
  (* "Ёлка № 5" in Windows-1251: Ё and № lie below its letters. *)
  Alcotest.(check string)
    "below its letters" "Ёлка № 5"
    (Encoding.to_utf_8 "\xA8\xEB\xEA\xE0 \xB9 5")

let accents_are_windows_1252 () =
  Alcotest.(check string)
    "French" "Ça été « bien » – oui"
    (Encoding.to_utf_8 "\xC7a \xE9t\xE9 \xAB bien \xBB \x96 oui")

(* Beside *)

let names = Alcotest.(list string)

let beside_finds_the_films_own () =
  let found =
    Beside.find ~film:"The Film.mkv"
      [
        "The Film.mkv";
        "the film.EN.srt";
        "The Film.srt";
        "The Film.pt-BR.forced.vtt";
        "The Film 2.srt";
        "Other.srt";
        "The Film.en.txt";
        "The Film.ass";
      ]
  in
  Alcotest.check names "files"
    [
      "The Film.ass";
      "The Film.pt-BR.forced.vtt";
      "The Film.srt";
      "the film.EN.srt";
    ]
    (List.map (fun (f : Beside.file) -> f.name) found);
  Alcotest.(check (list (pair (option string) (option string))))
    "languages and notes"
    [
      (None, None);
      (Some "pt-BR", Some "forced");
      (None, None);
      (Some "EN", None);
    ]
    (List.map (fun (f : Beside.file) -> (f.language, f.note)) found)

let beside_reads_subrip () =
  Alcotest.check timings "cues"
    [ (ms 500, ms 1500, "Hello there."); (ms 2000, ms 2900, "Two\nlines") ]
    (timing (Beside.read Subrip (file "en.srt")))

let beside_reads_subrip_without_blank_lines () =
  let srt =
    "1\n\
     00:00:01,000 --> 00:00:02,000\n\
     One\n\
     2\n\
     00:00:03,000 --> 00:00:04,000\n\
     Two\n"
  in
  Alcotest.(check (list string))
    "both" [ "One"; "Two" ]
    (plain (Beside.read Subrip srt))

let beside_skips_a_broken_cue () =
  let srt =
    "1\n\
     00:00:01,000 --> nonsense\n\
     Lost\n\n\
     2\n\
     00:00:03,000 --> 00:00:04,000\n\
     Kept\n"
  in
  Alcotest.(check (list string))
    "the good one" [ "Kept" ]
    (plain (Beside.read Subrip srt))

let beside_reads_webvtt () =
  let vtt =
    "WEBVTT\n\n\
     NOTE a note\n\n\
     intro\n\
     00:01.000 --> 00:02.500 align:start\n\
     One\n\n\
     01:00:00.000 --> 01:00:01.000\n\
     <i>Two</i>\n"
  in
  Alcotest.check timings "cues"
    [ (ms 1000, ms 2500, "One"); (ms 3_600_000, ms 3_601_000, "Two") ]
    (timing (Beside.read Webvtt vtt))

let beside_reads_ass () =
  Alcotest.check timings "cues"
    [ (ms 1000, ms 2500, "Привет, мир!\nВторая строка") ]
    (timing (Beside.read Ass (file "ru.ass")))

(* Matroska *)

let tracks =
  Alcotest.(
    list
      (of_pp (fun f (t : Track.t) ->
           Format.fprintf f "%d %a %a%s%s" t.number
             Fmt.(option string)
             t.language
             Fmt.(option string)
             t.name
             (if t.default then " default" else "")
             (if t.forced then " forced" else ""))))

let track number ?language ?name ?(default = false) () : Track.t =
  { number; language; name; default; forced = false }

let mkv () =
  let source = Source.of_string (file "film.mkv") in
  match Matroska.read source with
  | Ok t -> (source, t)
  | Error e -> Alcotest.fail (Matroska.error_to_string e)

let matroska_lists_its_subtitles () =
  let _, t = mkv () in
  Alcotest.check tracks "tracks"
    [
      track 2 ~language:"eng" ~name:"Full" ();
      track 3 ~language:"rus" ~name:"Полные" ~default:true ();
    ]
    (Matroska.tracks t)

let rec walk_all source t track place =
  match Matroska.walk source t track place ~clusters:1 with
  | cues, Some next -> cues @ walk_all source t track next
  | cues, None -> cues

let matroska_cues source t (track : Track.t) =
  match Matroska.start t with
  | None -> []
  | Some place -> walk_all source t track place

let matroska_walks_to_each_cue () =
  let source, t = mkv () in
  match Matroska.tracks t with
  | [ en; ru ] ->
      Alcotest.check timings "SubRip"
        [ (ms 500, ms 1500, "Hello there."); (ms 2000, ms 2900, "Two\nlines") ]
        (timing (matroska_cues source t en));
      Alcotest.check timings "ASS"
        [ (ms 1000, ms 2500, "Привет, мир!\nВторая строка") ]
        (timing (matroska_cues source t ru))
  | _ -> Alcotest.fail "two tracks"

let matroska_index_agrees_with_the_walk () =
  let source, t = mkv () in
  List.iter
    (fun track ->
      match Matroska.indexed source t track with
      | None -> ()
      | Some cues ->
          Alcotest.check timings "same"
            (timing (matroska_cues source t track))
            (timing cues))
    (Matroska.tracks t)

let matroska_refuses_others () =
  match Matroska.read (Source.of_string (file "film.mp4")) with
  | Error Not_matroska -> ()
  | Error Damaged -> Alcotest.fail "damaged"
  | Ok _ -> Alcotest.fail "read"

let matroska_cut_short_is_damaged () =
  match
    Matroska.read (Source.of_string (String.sub (file "film.mkv") 0 60))
  with
  | Error Damaged -> ()
  | Error Not_matroska -> Alcotest.fail "not Matroska"
  | Ok _ -> Alcotest.fail "read"

(* MP4 *)

let mp4 () =
  let source = Source.of_string (file "film.mp4") in
  match Mp4.read source with
  | Ok t -> (source, t)
  | Error e -> Alcotest.fail (Mp4.error_to_string e)

let mp4_lists_its_timed_text () =
  let _, t = mp4 () in
  Alcotest.check tracks "tracks" [ track 2 ~language:"eng" () ] (Mp4.tracks t)

let mp4_reads_its_cues () =
  let source, t = mp4 () in
  match Mp4.tracks t with
  | [ en ] ->
      Alcotest.check timings "cues"
        [ (ms 500, ms 1500, "Hello there."); (ms 2000, ms 2900, "Two\nlines") ]
        (timing (Mp4.cues source t en))
  | _ -> Alcotest.fail "one track"

let mp4_refuses_others () =
  match Mp4.read (Source.of_string (file "film.mkv")) with
  | Error Not_mp4 -> ()
  | Error Damaged -> Alcotest.fail "damaged"
  | Ok _ -> Alcotest.fail "read"

let () =
  Alcotest.run "subtitles"
    [
      ( "source",
        [
          reads_are_the_bytes_asked_for;
          Alcotest.test_case "reads outside are empty" `Quick
            reads_outside_are_empty;
          Alcotest.test_case "near reads are fetched once" `Quick
            near_reads_are_fetched_once;
        ] );
      ( "text",
        [
          Alcotest.test_case "markup keeps italic and bold" `Quick
            markup_keeps_italic_and_bold;
          Alcotest.test_case "markup drops other tags" `Quick
            markup_drops_other_tags_and_reads_entities;
          Alcotest.test_case "markup reads overrides" `Quick
            markup_reads_overrides_too;
          Alcotest.test_case "markup drops empty lines" `Quick
            markup_drops_empty_lines_and_spaces_round_them;
          Alcotest.test_case "ASS breaks and overrides" `Quick
            ass_reads_its_breaks_and_overrides;
          Alcotest.test_case "ASS drawings left out" `Quick
            ass_leaves_out_drawings_and_lookalikes;
        ] );
      ( "cues",
        [
          Alcotest.test_case "start until stop" `Quick
            cues_are_shown_from_start_until_stop;
          Alcotest.test_case "overlapping together" `Quick
            overlapping_cues_are_shown_together;
          Alcotest.test_case "empty or backwards left out" `Quick
            cues_that_say_nothing_or_go_back_are_left_out;
        ] );
      ( "encoding",
        [
          Alcotest.test_case "UTF-8" `Quick utf_8_is_kept_without_its_mark;
          Alcotest.test_case "UTF-16" `Quick utf_16_is_read_by_its_mark;
          Alcotest.test_case "Windows-1251" `Quick cyrillic_is_windows_1251;
          Alcotest.test_case "Windows-1252" `Quick accents_are_windows_1252;
        ] );
      ( "beside",
        [
          Alcotest.test_case "finds the film's own" `Quick
            beside_finds_the_films_own;
          Alcotest.test_case "SubRip" `Quick beside_reads_subrip;
          Alcotest.test_case "SubRip without blank lines" `Quick
            beside_reads_subrip_without_blank_lines;
          Alcotest.test_case "a broken cue skipped" `Quick
            beside_skips_a_broken_cue;
          Alcotest.test_case "WebVTT" `Quick beside_reads_webvtt;
          Alcotest.test_case "ASS" `Quick beside_reads_ass;
        ] );
      ( "matroska",
        [
          Alcotest.test_case "lists its subtitles" `Quick
            matroska_lists_its_subtitles;
          Alcotest.test_case "walks to each cue" `Quick
            matroska_walks_to_each_cue;
          Alcotest.test_case "index agrees with walk" `Quick
            matroska_index_agrees_with_the_walk;
          Alcotest.test_case "refuses others" `Quick matroska_refuses_others;
          Alcotest.test_case "cut short is damaged" `Quick
            matroska_cut_short_is_damaged;
        ] );
      ( "mp4",
        [
          Alcotest.test_case "lists its timed text" `Quick
            mp4_lists_its_timed_text;
          Alcotest.test_case "reads its cues" `Quick mp4_reads_its_cues;
          Alcotest.test_case "refuses others" `Quick mp4_refuses_others;
        ] );
    ]
