(* What the two tools' line formats share: tab-separated fields, four
   escapes, and a header naming the format and the Roc that wrote it. *)

exception Malformed of string

let malformed format = Printf.ksprintf (fun message -> raise (Malformed message)) format

let read_lines path =
  let text = In_channel.with_open_bin path In_channel.input_all in
  let lines = String.split_on_char '\n' text in
  (* The text ends with a newline, which leaves one empty piece. *)
  match List.rev lines with "" :: rest -> List.rev rest | _ -> lines

(* `\\`, tab, newline and carriage return are written `\\\\`, `\\t`, `\\n`,
   `\\r`; no other byte is escaped. *)
let unescape text =
  let out = Buffer.create (String.length text) in
  let length = String.length text in
  let rec from i =
    if i < length then
      if text.[i] = '\\' && i + 1 < length then begin
        (match text.[i + 1] with
         | 'n' -> Buffer.add_char out '\n'
         | 't' -> Buffer.add_char out '\t'
         | 'r' -> Buffer.add_char out '\r'
         | '\\' -> Buffer.add_char out '\\'
         | other -> malformed "an unknown escape \\%c in %S" other text);
        from (i + 2)
      end
      else begin
        Buffer.add_char out text.[i];
        from (i + 1)
      end
  in
  from 0;
  Buffer.contents out

let int_field name text =
  match int_of_string_opt text with Some n -> n | None -> malformed "%s is not a number: %S" name text

let span_fields ~line ~column ~end_line ~end_column =
  Span.of_fields ~line:(int_field "line" line) ~column:(int_field "column" column)
    ~end_line:(int_field "end line" end_line) ~end_column:(int_field "end column" end_column)

(* The header's Roc version, after checking the words before it. *)
let header_version ~expected_words line =
  let words = String.split_on_char ' ' line in
  let n = List.length expected_words in
  if List.length words = n + 1 && List.filteri (fun i _ -> i < n) words = expected_words then
    List.nth words n
  else malformed "the header %S is not `%s <roc-version>`" line (String.concat " " expected_words)
