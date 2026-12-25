type t = Words of string list | Json of string

let file_lines path = String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all)

let words_of_text s =
  let spaced = String.map (fun c -> match c with '\t' | '\n' | '\r' | '\011' | '\012' -> ' ' | c -> c) s in
  List.filter (( <> ) "") (String.split_on_char ' ' spaced)

let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 0x20 -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let races oracles =
  List.filter_map
    (fun line ->
      match String.split_on_char '\t' line with
      | [ "race-input"; _; path; _; input ] -> Some (path, List.filter (( <> ) "") (String.split_on_char ' ' input))
      | _ -> None)
    (file_lines (Filename.concat oracles "MANIFEST"))

let of_program ~races source : t =
  let arguments_line path =
    if not (Sys.file_exists (Corpus.source path)) then None
    else
      List.find_map
        (fun line ->
          match String.starts_with ~prefix:"// arguments-json:" line, String.starts_with ~prefix:"// arguments:" line with
          | true, _ -> Some (Json (String.trim (String.sub line 18 (String.length line - 18))))
          | _, true -> Some (Words (words_of_text (String.sub line 13 (String.length line - 13))))
          | _ -> None)
        (List.filteri (fun i _ -> i < 2) (file_lines (Corpus.source path)))
  in
  match arguments_line source with
  | Some found -> found
  | None -> (
      match List.find_opt (fun (path, _) -> Filename.check_suffix source ("/" ^ path)) races with
      | Some (_, words) -> Words words
      | None -> Words [])

let json (t : t) = match t with Words words -> "[" ^ String.concat "," (Long_lists.map json_string words) ^ "]" | Json raw -> raw

type json = Literal of string | Text of string | Items of json list | Fields of (string * json) list

let json_value text =
  let n = String.length text in
  let at = ref 0 in
  let stop why = failwith (Printf.sprintf "the JSON `%s`: %s at character %d" text why !at) in
  let rec skip () = if !at < n && (text.[!at] = ' ' || text.[!at] = '\t') then (incr at; skip ()) in
  let expect c = skip (); if !at < n && text.[!at] = c then incr at else stop (Printf.sprintf "no `%c`" c) in
  let text_at () =
    expect '"';
    let b = Buffer.create 16 in
    let escaped c =
      match c with
      | '"' | '\\' | '/' -> Buffer.add_char b c
      | 'b' -> Buffer.add_char b '\b'
      | 'f' -> Buffer.add_char b '\012'
      | 'n' -> Buffer.add_char b '\n'
      | 'r' -> Buffer.add_char b '\r'
      | 't' -> Buffer.add_char b '\t'
      | 'u' -> (
        let is_hex c : bool = match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
        let code = if !at + 4 <= n && String.for_all is_hex (String.sub text !at 4) then int_of_string_opt ("0x" ^ String.sub text !at 4) else None in
        match code with
        | Some code when code < 0xD800 || code > 0xDFFF -> at := !at + 4; Buffer.add_utf_8_uchar b (Uchar.of_int code)
        | Some _ -> stop "a surrogate's escape"
        | None -> stop "a \\u with no four hex digits")
      | _ -> stop "an escape JSON has no such character for"
    in
    while !at < n && text.[!at] <> '"' do
      if text.[!at] = '\\' && !at + 1 < n then (let c = text.[!at + 1] in at := !at + 2; escaped c)
      else (Buffer.add_char b text.[!at]; incr at)
    done;
    expect '"';
    Buffer.contents b
  in
  let rec value () =
    skip ();
    if !at >= n then stop "no value"
    else
      match text.[!at] with
      | '"' -> Text (text_at ())
      | '[' ->
          incr at;
          skip ();
          if !at < n && text.[!at] = ']' then (incr at; Items [])
          else
            let items = ref [ value () ] in
            skip ();
            while !at < n && text.[!at] = ',' do incr at; items := value () :: !items; skip () done;
            expect ']';
            Items (List.rev !items)
      | '{' ->
          incr at;
          skip ();
          if !at < n && text.[!at] = '}' then (incr at; Fields [])
          else
            let field () = let name = text_at () in expect ':'; (name, value ()) in
            let fields = ref [ field () ] in
            skip ();
            while !at < n && text.[!at] = ',' do incr at; skip (); fields := field () :: !fields; skip () done;
            expect '}';
            Fields (List.rev !fields)
      | _ ->
          let start = !at in
          while !at < n && not (String.contains ",]} \t" text.[!at]) do incr at done;
          if !at = start then stop "no value" else Literal (String.sub text start (!at - start))
  in
  let v = value () in
  skip ();
  if !at <> n then stop "text past the value" else v

let texts_of_json text =
  match json_value text with
  | Items items -> Long_lists.map (function Text t -> t | Literal _ | Items _ | Fields _ -> failwith ("the JSON `" ^ text ^ "` holds an item that is no string")) items
  | Literal _ | Text _ | Fields _ -> failwith ("the JSON `" ^ text ^ "` is no list")
