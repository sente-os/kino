type run = { text : string; italic : bool; bold : bool }
type line = run list
type t = line list
type syntax = Markup | Ass

let all_digits s =
  String.length s > 0 && String.for_all (fun c -> c >= '0' && c <= '9') s

(* An override's tag, such as [i1] or [b700]: its number where only digits
   follow its name, so that [blur] and [bord] are not [b]'s. *)
let switch tag name =
  let n = String.length name in
  if String.length tag < n || not (String.equal (String.sub tag 0 n) name) then
    None
  else
    let rest = String.sub tag n (String.length tag - n) in
    if String.equal rest "" then Some 0
    else if all_digits rest then int_of_string_opt rest
    else None

let entities =
  [
    ("amp", "&");
    ("lt", "<");
    ("gt", ">");
    ("nbsp", " ");
    ("quot", "\"");
    ("apos", "'");
  ]

let trim_line line =
  let trim_start = function
    | (r : run) :: rest ->
        let i = ref 0 in
        while !i < String.length r.text && r.text.[!i] = ' ' do
          incr i
        done;
        { r with text = String.sub r.text !i (String.length r.text - !i) }
        :: rest
    | [] -> []
  in
  let trim_end runs =
    match List.rev runs with
    | (r : run) :: rest ->
        let n = ref (String.length r.text) in
        while !n > 0 && r.text.[!n - 1] = ' ' do
          decr n
        done;
        List.rev ({ r with text = String.sub r.text 0 !n } :: rest)
    | [] -> []
  in
  List.filter
    (fun (r : run) -> not (String.equal r.text ""))
    (trim_end (trim_start line))

let parse syntax s =
  let lines = ref [] and runs = ref [] in
  let b = Buffer.create 64 in
  let italic = ref false and bold = ref false and drawing = ref false in
  let end_run () =
    if Buffer.length b > 0 then (
      runs :=
        { text = Buffer.contents b; italic = !italic; bold = !bold } :: !runs;
      Buffer.clear b)
  in
  let style ~italic:i ~bold:o =
    if not (Bool.equal i !italic && Bool.equal o !bold) then (
      end_run ();
      italic := i;
      bold := o)
  in
  let end_line () =
    end_run ();
    lines := List.rev !runs :: !lines;
    runs := []
  in
  let add c =
    if not !drawing then Buffer.add_char b (if c = '\t' then ' ' else c)
  in
  (* ASS's \b is 1 or a weight, bold from 600 on. *)
  let override block =
    List.iter
      (fun tag ->
        match (switch tag "i", switch tag "b", switch tag "p") with
        | Some n, _, _ -> style ~italic:(n > 0) ~bold:!bold
        | None, Some n, _ -> style ~italic:!italic ~bold:(n = 1 || n >= 600)
        | None, None, Some n ->
            end_run ();
            drawing := n > 0
        | None, None, None ->
            if String.equal tag "r" then style ~italic:false ~bold:false)
      (String.split_on_char '\\' block)
  in
  let tag name =
    match String.lowercase_ascii (String.trim name) with
    | "i" -> style ~italic:true ~bold:!bold
    | "/i" -> style ~italic:false ~bold:!bold
    | "b" -> style ~italic:!italic ~bold:true
    | "/b" -> style ~italic:!italic ~bold:false
    | _ -> ()
  in
  let n = String.length s in
  let rec go i =
    if i < n then
      match (s.[i], syntax) with
      | '\n', Markup ->
          end_line ();
          go (i + 1)
      | '\r', (Markup | Ass) -> go (i + 1)
      | '\\', Ass when i + 1 < n -> (
          match s.[i + 1] with
          | 'N' ->
              end_line ();
              go (i + 2)
          | 'n' | 'h' ->
              add ' ';
              go (i + 2)
          | _ ->
              add '\\';
              go (i + 1))
      | '{', (Markup | Ass) when i + 1 < n && s.[i + 1] = '\\' -> (
          match String.index_from_opt s i '}' with
          | Some j ->
              override (String.sub s (i + 1) (j - i - 1));
              go (j + 1)
          | None ->
              add '{';
              go (i + 1))
      | '<', Markup -> (
          match String.index_from_opt s i '>' with
          | Some j ->
              tag (String.sub s (i + 1) (j - i - 1));
              go (j + 1)
          | None ->
              add '<';
              go (i + 1))
      | '&', Markup -> (
          let entity =
            match String.index_from_opt s i ';' with
            | Some j when j - i <= 6 ->
                Option.map
                  (fun text -> (text, j))
                  (List.assoc_opt (String.sub s (i + 1) (j - i - 1)) entities)
            | Some _ | None -> None
          in
          match entity with
          | Some (text, j) ->
              String.iter add text;
              go (j + 1)
          | None ->
              add '&';
              go (i + 1))
      | c, (Markup | Ass) ->
          add c;
          go (i + 1)
  in
  go 0;
  end_line ();
  List.filter_map
    (fun line -> match trim_line line with [] -> None | line -> Some line)
    (List.rev !lines)

let of_plain s =
  List.filter_map
    (fun line ->
      match trim_line [ { text = line; italic = false; bold = false } ] with
      | [] -> None
      | line -> Some line)
    (String.split_on_char '\n'
       (String.map (function '\r' | '\t' -> ' ' | c -> c) s))

let of_markup = parse Markup
let of_ass = parse Ass

let to_string t =
  String.concat "\n"
    (List.map
       (fun line -> String.concat "" (List.map (fun (r : run) -> r.text) line))
       t)
