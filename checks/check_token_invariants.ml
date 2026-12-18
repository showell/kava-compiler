let punctuators =
  [ ">>>="; "==="; "!=="; "**="; "..."; "<<="; ">>="; ">>>"; "&&="; "||="; "??="; "=>"; "=="; "!="; "<="; ">="; "&&"; "||"; "??"; "?."; "++";
    "--"; "+="; "-="; "*="; "/="; "%="; "**"; "<<"; ">>"; "&="; "|="; "^="; "{"; "}"; "("; ")"; "["; "]"; ";"; ","; "<"; ">"; "+"; "-"; "*";
    "/"; "%"; "!"; "="; "."; ":"; "?"; "&"; "|"; "^"; "~"; "@"; "#" ]

exception Broken of string

let broken fmt = Printf.ksprintf (fun why -> raise (Broken why)) fmt

let is_digit c : bool = c >= '0' && c <= '9'
let is_hex c : bool = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
let is_name_start c : bool = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'
let is_name_part c : bool = is_name_start c || is_digit c

let byte text i = if i < String.length text then text.[i] else '\000'

let hex_value c = if is_digit c then Char.code c - 48 else if c >= 'a' then Char.code c - 87 else Char.code c - 55

let decoded text ~from ~stop =
  let out = Buffer.create (stop - from) in
  let hex_code at n =
    let rec go k code = if k = n then code else if is_hex (byte text (at + k)) then go (k + 1) ((code * 16) + hex_value (byte text (at + k))) else broken "an escape without its hexadecimal digits" in
    go 0 0
  in
  let rec walk i =
    if i < stop then
      if text.[i] <> '\\' then (Buffer.add_char out text.[i]; walk (i + 1))
      else
        match byte text (i + 1) with
        | 'n' -> Buffer.add_char out '\n'; walk (i + 2)
        | 't' -> Buffer.add_char out '\t'; walk (i + 2)
        | 'r' -> Buffer.add_char out '\r'; walk (i + 2)
        | 'b' -> Buffer.add_char out '\b'; walk (i + 2)
        | 'f' -> Buffer.add_char out '\012'; walk (i + 2)
        | 'v' -> Buffer.add_char out '\011'; walk (i + 2)
        | '0' when not (is_digit (byte text (i + 2))) -> Buffer.add_char out '\000'; walk (i + 2)
        | 'x' -> Buffer.add_utf_8_uchar out (Uchar.of_int (hex_code (i + 2) 2)); walk (i + 4)
        | 'u' -> Buffer.add_utf_8_uchar out (Uchar.of_int (hex_code (i + 2) 4)); walk (i + 6)
        | '\n' -> walk (i + 2)
        | other -> Buffer.add_char out other; walk (i + 2)
  in
  walk from;
  Buffer.contents out

let rec unescaped_stop text from stops =
  if from >= String.length text then String.length text
  else if text.[from] = '\\' then unescaped_stop text (from + 2) stops
  else if stops from then from
  else unescaped_stop text (from + 1) stops

let number_end text at =
  let rec past_digits i = if is_digit (byte text i) then past_digits (i + 1) else i in
  if byte text at = '0' && (byte text (at + 1) = 'x' || byte text (at + 1) = 'X') then
    let rec past_hex i = if is_hex (byte text i) then past_hex (i + 1) else i in
    past_hex (at + 2)
  else
    let whole = past_digits at in
    let fraction = if byte text whole = '.' then past_digits (whole + 1) else whole in
    match byte text fraction with
    | 'e' | 'E' ->
      let digits = match byte text (fraction + 1) with '+' | '-' -> fraction + 2 | _ -> fraction + 1 in
      if is_digit (byte text digits) then past_digits digits else fraction
    | _ -> fraction

let gap_has_newline text ~from ~stop =
  let rec walk i newline =
    if i >= stop then (if i > stop then broken "a comment runs into the token"; newline)
    else
      match text.[i] with
      | ' ' | '\t' | '\r' -> walk (i + 1) newline
      | '\n' -> walk (i + 1) true
      | '/' when byte text (i + 1) = '/' -> (
        match String.index_from_opt text i '\n' with Some nl -> walk nl newline | None -> walk (String.length text) newline)
      | '/' when byte text (i + 1) = '*' ->
        let rec close j = if j + 1 >= String.length text then broken "a block comment in the gap never ends" else if text.[j] = '*' && text.[j + 1] = '/' then j else close (j + 1) in
        let j = close (i + 2) in
        walk (j + 2) (newline || String.contains (String.sub text i (j - i)) '\n')
      | other -> broken "the gap before it holds %C at byte %d, neither a blank nor a comment" other i
  in
  walk from false

let line_starts text =
  let starts = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
  Array.of_list (List.rev !starts)

let byte_offset starts text (place : Lexer.source_position) =
  if place.line < 1 || place.line > Array.length starts then broken "line %d, but the text has %d" place.line (Array.length starts);
  let start = starts.(place.line - 1) in
  let line_end = if place.line < Array.length starts then starts.(place.line) - 1 else String.length text in
  let at = start + place.column - 1 in
  if place.column < 1 || at > line_end then broken "column %d, past line %d's %d bytes" place.column place.line (line_end - start);
  if place.offset <> at then broken "its offset is byte %d, but its line and column name byte %d" place.offset at;
  at

let describe (token : Lexer.token) =
  let kind =
    match token.kind with
    | Number (value, _) -> Printf.sprintf "Number %h" value
    | Text text -> Printf.sprintf "Text %S" text
    | Name text -> "Name " ^ text
    | Punct text -> "Punct " ^ text
    | Template_whole text -> Printf.sprintf "Whole %S" text
    | Template_head (text, _) -> Printf.sprintf "Head %S" text
    | Template_middle (text, _) -> Printf.sprintf "Middle %S" text
    | Template_tail text -> Printf.sprintf "Tail %S" text
    | End -> "End"
  in
  Printf.sprintf "%s at %d:%d" kind token.position.line token.position.column

let token_end text starts at (token : Lexer.token) =
  let spelled s =
    if String.length s = 0 || at + String.length s > String.length text || String.sub text at (String.length s) <> s then
      broken "the source there is not %S" s;
    at + String.length s
  in
  let template ~first ~substitution_place =
    if byte text at <> first then broken "the source there is %C, not %C" (byte text at) first;
    let stop = unescaped_stop text (at + 1) (fun i -> text.[i] = '`' || (text.[i] = '$' && byte text (i + 1) = '{')) in
    let is_closing : bool = byte text stop = '`' in
    let closes : bool = Option.is_none substitution_place in
    if is_closing <> closes then broken "ends at %s" (if is_closing then "a backquote" else "a ${");
    (match substitution_place with
     | Some place ->
       let substitution_byte = byte_offset starts text place in
       if substitution_byte <> stop then broken "its substitution place is at byte %d, but the first backquote or ${ after it is at byte %d" substitution_byte stop
     | None -> ());
    (decoded text ~from:(at + 1) ~stop, if is_closing then stop + 1 else stop + 2)
  in
  let value_is expected got = if expected <> got then broken "its value is %S, but the source decodes to %S" expected got in
  match token.kind with
  | Name s ->
    if not (is_name_start s.[0]) then broken "a name that starts with %C" s.[0];
    let stop = spelled s in
    if is_name_part (byte text stop) then broken "a name's byte follows it";
    stop
  | Punct s ->
    if not (List.mem s punctuators) then broken "%S is no punctuator the check knows" s;
    let stop = spelled s in
    let starts p = at + String.length p <= String.length text && String.sub text at (String.length p) = p in
    (match List.find_opt (fun p -> String.length p > String.length s && starts p) punctuators with
     | Some longer -> broken "the source there starts with %S, a longer punctuator than %S" longer s
     | None -> ());
    stop
  | Number (value, spelling) ->
    let stop = number_end text at in
    if stop = at then broken "no number starts there";
    let source = String.sub text at (stop - at) in
    let read = float_of_string source in
    if Int64.bits_of_float read <> Int64.bits_of_float value then broken "its value is %h, but the source %S reads %h" value source read;
    let hex = String.length source > 1 && (source.[1] = 'x' || source.[1] = 'X') in
    let decimal = (not hex) && String.exists (fun c -> c = '.' || c = 'e' || c = 'E') source in
    if decimal <> (spelling = Decimal) then broken "%S is spelled as %s" source (if decimal then "a decimal" else "an integer");
    if is_name_part (byte text stop) then broken "a name's byte follows the number %S" source;
    stop
  | Text s ->
    let quote = byte text at in
    if quote <> '"' && quote <> '\'' then broken "the source there is %C, not a quote" quote;
    let close = unescaped_stop text (at + 1) (fun i -> text.[i] = quote) in
    if close >= String.length text then broken "its string never closes";
    value_is s (decoded text ~from:(at + 1) ~stop:close);
    close + 1
  | Template_whole s -> let got, stop = template ~first:'`' ~substitution_place:None in value_is s got; stop
  | Template_head (s, place) -> let got, stop = template ~first:'`' ~substitution_place:(Some place) in value_is s got; stop
  | Template_middle (s, place) -> let got, stop = template ~first:'}' ~substitution_place:(Some place) in value_is s got; stop
  | Template_tail s -> let got, stop = template ~first:'}' ~substitution_place:None in value_is s got; stop
  | End -> if at <> String.length text then broken "End at byte %d, but the text has %d" at (String.length text); at

let check_tokens text (tokens : Lexer.token array) =
  let starts = line_starts text in
  let count = Array.length tokens in
  if count = 0 || tokens.(count - 1).kind <> End then broken "the last token is not End";
  let _ =
    Array.fold_left
      (fun (index, previous_end) (token : Lexer.token) ->
        try
          if token.kind = End && index < count - 1 then broken "End before the last token";
          let at = byte_offset starts text token.position in
          if at < previous_end then broken "it starts at byte %d, inside the token before it (which ends at byte %d)" at previous_end;
          let newline = gap_has_newline text ~from:previous_end ~stop:at in
          let expected = if token.kind = End || index = 0 || newline then Lexer.New_line else Same_line in
          if token.before <> expected then
            broken "it is %s, but %s" (if token.before = New_line then "New_line" else "Same_line")
              (if newline then "a newline lies before it" else "no newline lies between it and the token before");
          let stop = token_end text starts at token in
          if token.end_offset <> stop then broken "its end_offset is %d, but the source has it end at byte %d" token.end_offset stop;
          (index + 1, stop)
        with Broken why -> broken "token %d (%s): %s" index (describe token) why)
      (0, 0) tokens
  in
  count

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map (fun folder -> Corpus.programs folder ~marker:".tree") folders in
    let inputs, faults, tokens =
      List.fold_left
        (fun (inputs, faults, tokens) path ->
          let text = Oracle_compare.text path in
          let lexed = Lexer.tokens text in
          match lexed with
          | Error _ -> (inputs + 1, faults + 1, tokens)
          | Ok lexed -> (
            match check_tokens text (Array.of_list lexed) with
            | tokens_held -> (inputs + 1, faults, tokens + tokens_held)
            | exception Broken why ->
              Printf.printf "token invariants: %d inputs held; %s breaks one: %s\n" inputs path why;
              exit 1))
        (0, 0, 0) all
    in
    if inputs = 0 then (print_endline "token invariants: no inputs"; exit 1);
    if tokens = 0 then (Printf.printf "token invariants: %d inputs, every one a lexer fault: no token checked\n" inputs; exit 1);
    Printf.printf "token invariants: %d inputs (%d lexer faults), %d tokens hold\n" inputs faults tokens
  | _ ->
    prerr_endline "usage: check_token_invariants.exe <folder>...";
    exit 2
