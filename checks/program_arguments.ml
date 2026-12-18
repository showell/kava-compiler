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

let substring_at s needle =
  let n = String.length needle and m = String.length s in
  let rec look i = if i + n > m then None else if String.sub s i n = needle then Some i else look (i + 1) in
  look 0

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
  let twin =
    let marker = "/kava/tests/wasm/" in
    match substring_at source marker with
    | Some at -> Some (String.sub source 0 at ^ "/wasm/tests/" ^ String.sub source (at + String.length marker) (String.length source - at - String.length marker))
    | None -> None
  in
  match arguments_line source with
  | Some found -> found
  | None -> (
      match Option.bind twin arguments_line with
      | Some found -> found
      | None -> (
          match List.find_opt (fun (path, _) -> Filename.check_suffix source ("/" ^ path)) races with
          | Some (_, words) -> Words words
          | None -> Words []))

let json (t : t) = match t with Words words -> "[" ^ String.concat "," (Long_lists.map json_string words) ^ "]" | Json raw -> raw
