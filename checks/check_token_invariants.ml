(* Hand-written, not generated. Gate 3's token check, which needs no oracle:
   every input under the folders given (each file whose name ends in `.js`)
   is lexed, and each token must agree with the source it came from. The
   token oracle retired (docs/GATES.md); this holds what it held for every
   input, the inputs whose parse faults included.

     check_token_invariants.exe <folder>...

   The rules, for a text the lexer accepts:

   - Place: a token's line and column name one byte of the text: the line
     is 1 plus the newlines before it, the column 1 plus the bytes since
     that line's start (a column counts bytes, not characters).
   - Spelling: the source at that byte is the token. A name or a
     punctuator is its spelling, byte for byte, and a name is never
     followed by a name's byte. A punctuator is one of PUNCTUATORS (this
     check's own list, so a change to the lexer's shows here), and the
     longest of them the source there starts with: `==` is never `=` `=`. A number is the longest number text there
     (`0x` and hex digits; or digits, `.` and digits, and an exponent), its
     value that text read as a float, bit for bit; it is a Decimal exactly
     when the text holds a `.` or an exponent and is not hexadecimal, and a
     name's byte never follows it. A string starts with its quote, ends at
     the next quote no backslash escapes, and its value is the text between
     with the escapes decoded.
   - Templates: a piece starts at its backquote (a whole or a head) or at
     the `}` closing a substitution (a middle or a tail), and ends at the
     first backquote or `${` after that start that no backslash escapes: a
     backquote for a whole or a tail, `${` for a head or a middle. A head's
     or a middle's substitution place is that `${`. Its value is the text
     between, decoded.
   - Gaps: between one token's last byte and the next token's first, only
     spaces, tabs, carriage returns, newlines and comments (`//` to the
     line's end, `/*` to `*/`).
   - Line breaks: a token is New_line exactly when it is the first, or a
     newline lies in the gap before it (a newline inside a block comment
     counts; one inside a string or a template doesn't). End is always
     New_line.
   - End: exactly one, the last token, at the byte past the text's end.
   - End offset: a token's end_offset is the byte past its spelling as the
     rules above find it in the source (End's, the text's length).

   And for every text, faults included: Lexer.spanned_tokens, the middle's
   tokens, gives what Lexer.tokens gives, each token spanned from its own
   first byte to its end_offset (check_spans).

   It prints one line, `token invariants: <inputs> inputs (<faults> lexer
   faults), <tokens> tokens hold`, or the first token that breaks a rule,
   with its file, index, place and the rule, and exits 1. *)

let read path = In_channel.with_open_bin path In_channel.input_all

(* Every punctuator the subset reads: JavaScript's, as the lexer knows
   them, `}` included (the lexer reads it apart, for templates). *)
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

(* The byte at [i], or '\000' past the end (a source holds no NUL). *)
let byte text i = if i < String.length text then text.[i] else '\000'

let hex_value c = if is_digit c then Char.code c - 48 else if c >= 'a' then Char.code c - 87 else Char.code c - 55

(* The text from [from] to [stop], its escapes decoded as JavaScript's: the
   one-letter escapes, \0 (not before a digit), \xHH, \uHHHH, a backslash
   before a newline standing for nothing, and any other byte for itself. *)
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

(* The first index from [from] where [stops] holds, skipping each backslash
   and the byte after it; the text's length when none does. *)
let rec unescaped_stop text from stops =
  if from >= String.length text then String.length text
  else if text.[from] = '\\' then unescaped_stop text (from + 2) stops
  else if stops from then from
  else unescaped_stop text (from + 1) stops

(* The end of the longest number text at [at]. *)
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

(* The gap from [from] to [stop]: only blanks and comments. Whether it holds
   a newline. *)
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

(* Each line's first byte. *)
let line_starts text =
  let starts = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
  Array.of_list (List.rev !starts)

(* The byte a place names, which must lie on its line (or be the byte past
   the text's end, on the last line). *)
let byte_offset starts text (place : Lexer.source_position) =
  if place.line < 1 || place.line > Array.length starts then broken "line %d, but the text has %d" place.line (Array.length starts);
  let start = starts.(place.line - 1) in
  let line_end = if place.line < Array.length starts then starts.(place.line) - 1 else String.length text in
  let at = start + place.column - 1 in
  if place.column < 1 || at > line_end then broken "column %d, past line %d's %d bytes" place.column place.line (line_end - start);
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

(* The byte past the token at [at], checking its spelling. *)
let token_end text starts at (token : Lexer.token) =
  let spelled s =
    if String.length s = 0 || at + String.length s > String.length text || String.sub text at (String.length s) <> s then
      broken "the source there is not %S" s;
    at + String.length s
  in
  (* A piece's text and the byte past it; [substitution_place], a head's or a
     middle's `${` place, must be where the piece ends. *)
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

(* Checks every token of [text]; gives how many there were. *)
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

(* The spans rule: Lexer.spanned_tokens, which the middle reads
   (front_end/kava_tokens.ml), gives [tokens]' answer: the same fault, or the
   same tokens, field for field (a kind compared with `compare`, so a NaN
   number is its own equal), each spanned from the byte it starts at to its
   end_offset, and End's span the text's length, twice. *)
let check_spans text (tokens : (Lexer.token list, Lexer.fault) result) =
  match (tokens, Lexer.spanned_tokens text) with
  | Error fault, Error spanned_fault -> if fault <> spanned_fault then broken "spanned_tokens faults with %S, tokens with %S" spanned_fault.why fault.why
  | Error fault, Ok _ -> broken "tokens faults with %S, but spanned_tokens gives tokens" fault.why
  | Ok _, Error fault -> broken "spanned_tokens faults with %S, but tokens gives tokens" fault.why
  | Ok lexed, Ok spanned ->
    if List.length lexed <> List.length spanned then broken "spanned_tokens gives %d tokens, tokens %d" (List.length spanned) (List.length lexed);
    let starts = line_starts text in
    List.iteri
      (fun index ((token : Lexer.token), (spanned, start, stop)) ->
        if compare token spanned <> 0 then broken "token %d: tokens gives %s, spanned_tokens %s" index (describe token) (describe spanned);
        let at = byte_offset starts text token.position in
        if start <> at then broken "token %d (%s): its span starts at byte %d, the token at byte %d" index (describe token) start at;
        if stop <> token.end_offset then broken "token %d (%s): its span ends at byte %d, its end_offset is %d" index (describe token) stop token.end_offset;
        if token.kind = End && stop <> String.length text then broken "End's span ends at byte %d, not the text's length" stop)
      (Long_lists.combine lexed spanned)

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map Oracle_compare.inputs folders in
    let inputs, faults, tokens =
      List.fold_left
        (fun (inputs, faults, tokens) path ->
          let text = read path in
          let lexed = Lexer.tokens text in
          (match check_spans text lexed with
           | () -> ()
           | exception Broken why ->
             Printf.printf "token invariants: %d inputs held; %s breaks the spans rule: %s\n" inputs path why;
             exit 1);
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
    (* Every input a lexer fault would hold no token to any rule. *)
    if tokens = 0 then (Printf.printf "token invariants: %d inputs, every one a lexer fault: no token checked\n" inputs; exit 1);
    Printf.printf "token invariants: %d inputs (%d lexer faults), %d tokens hold\n" inputs faults tokens
  | _ ->
    prerr_endline "usage: check_token_invariants.exe <folder>...";
    exit 2
