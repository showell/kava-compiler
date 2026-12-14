(* Cut over from the transpiler's output for js/roc/Lexer.roc at commit
   a1e3cf0; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* The lexer: a source's text to its tokens, or the first fault. Byte
   indices, lines, columns and depths are native ints (docs/GATES.md, the
   number divergence report): they count bytes of a text in memory. *)

open Roc

type spelling = Integer | Decimal

type break = Same_line | New_line

(* Where something starts in the source: its line and its column, each
   counted from 1. Ast's Where is this type: port/cut_over_shapes.txt. *)
type source_position = { line : int; column : int }

(* A template's head or middle holds its text and where its `${` is (the
   place of the substitution it opens); a whole or a tail, its text. *)
type token_kind = Number of float * spelling | Text of string | Name of string | Punct of string | Template_whole of string | Template_head of string * source_position | Template_middle of string * source_position | Template_tail of string | End

(* Roc's `==` on Lexer.TokenKind, for the transpiled middle layers
   (port/names.txt names it): two kinds are equal when they are the same
   constructor and its payloads are equal. A string payload is compared
   byte for byte; a number by IEEE equality of its value (so NaN equals
   nothing) and by its spelling. Roc's TemplateHead and TemplateMiddle hold
   a text and nothing else, so of the hand lexer's Template_head and
   Template_middle only the text is compared: the substitution place, the
   hand lexer's addition, is not. *)
let token_kind_is_eq (a : token_kind) (b : token_kind) : bool =
  match (a, b) with
  | Number (x, s), Number (y, t) -> x = y && s = t
  | Text x, Text y | Name x, Name y | Punct x, Punct y | Template_whole x, Template_whole y | Template_tail x, Template_tail y -> String.equal x y
  | Template_head (x, _), Template_head (y, _) | Template_middle (x, _), Template_middle (y, _) -> String.equal x y
  | End, End -> true
  | (Number _ | Text _ | Name _ | Punct _ | Template_whole _ | Template_head _ | Template_middle _ | Template_tail _ | End), _ -> false

(* [end_offset] is the byte offset just past the token's last byte, where
   the scan went on from: for a template head or middle, past its `${`. *)
type token = { kind : token_kind; position : source_position; before : break; end_offset : int }

type fault = { why : string; position : source_position }

(* The scan so far: the byte index [at], the current line's number and the
   index of its first byte, how many `{` are open, the `{` depth at which
   each template substitution still open was opened (innermost first), the
   tokens (newest first), and the break before the next token. *)
type scan = { at : int; line : int; line_start : int; depth : int; open_templates : int list; tokens : token list; before : break }

type piece = Head | Middle

(* The source's byte at [index], or '\000' past its end: the scans stop on
   it, and [tokens] refuses a source that holds one. *)
let byte_at (src : string) (index : int) : char = if index < String.length src then src.[index] else '\000'

(* The position of byte [at] on the line that starts at byte [line_start]:
   the one home of the column rule. *)
let position_at ~(line : int) ~(line_start : int) (at : int) : source_position = { line; column = at - line_start + 1 }

let fault_at (scanner : scan) (why : string) : fault =
  { why; position = position_at ~line:scanner.line ~line_start:scanner.line_start scanner.at }

let is_digit (c : char) : bool = match c with '0' .. '9' -> true | _ -> false

let is_name_start (c : char) : bool = match c with 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' -> true | _ -> false

let is_name_part (c : char) : bool = is_name_start c || is_digit c

(* The index of the newline that ends the line [from] is on, or the
   source's length. *)
let rec line_end (src : string) (from : int) : int = if from < String.length src && src.[from] <> '\n' then line_end src (from + 1) else from

(* The scan past a block comment that starts at [scanner.at], its newlines
   counted. *)
let past_block_comment (src : string) (scanner : scan) : (scan, fault) result =
  let rec scan i line line_start before =
    if i >= String.length src then Error (fault_at scanner "a comment that never ends")
    else if src.[i] = '*' && byte_at src (i + 1) = '/' then Ok { scanner with at = i + 2; line; line_start; before }
    else if src.[i] = '\n' then scan (i + 1) (line + 1) (i + 1) New_line
    else scan (i + 1) line line_start before
  in
  scan (scanner.at + 2) scanner.line scanner.line_start scanner.before

let hex_value (c : char) : int option =
  match c with
  | '0' .. '9' -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

(* The escape whose backslash is at [at], its bytes added to [out]: the
   index just past it, or its fault. A \x or \u escape adds its character's
   UTF-8 bytes; any other byte after the backslash stands for itself, so
   what [out] holds is always whole characters. *)
let add_escape (out : Buffer.t) (src : string) (scanner : scan) (at : int) : (int, fault) result =
  let add_char c = Buffer.add_char out c; Ok (at + 2) in
  let add_character code next = Buffer.add_utf_8_uchar out (Uchar.of_int code); Ok next in
  match byte_at src (at + 1) with
  | 'n' -> add_char '\n'
  | 't' -> add_char '\t'
  | 'r' -> add_char '\r'
  | 'b' -> add_char '\b'
  | 'f' -> add_char '\012'
  | 'v' -> add_char '\011'
  | '0' -> if is_digit (byte_at src (at + 2)) then Error (fault_at scanner "unsupported: an octal escape") else add_char '\000'
  | 'x' -> (
    match (hex_value (byte_at src (at + 2)), hex_value (byte_at src (at + 3))) with
    | Some high, Some low -> add_character ((high * 16) + low) (at + 4)
    | _ -> Error (fault_at scanner "a \\x escape without two hexadecimal digits"))
  | 'u' ->
    let digits = List.filter_map (fun k -> hex_value (byte_at src (at + k))) [ 2; 3; 4; 5 ] in
    if List.length digits < 4 then Error (fault_at scanner "unsupported: a \\u escape other than four hexadecimal digits")
    else
      let code = List.fold_left (fun code digit -> (code * 16) + digit) 0 digits in
      if code >= 0xD800 && code <= 0xDFFF then Error (fault_at scanner "unsupported: a \\u escape of half a surrogate pair")
      else add_character code (at + 6)
  | '\n' -> Ok (at + 2)
  | '\000' -> Error (fault_at scanner "a string that never ends")
  | c -> add_char c

(* The scan with one more token, which ends at byte [stop]: the scan goes
   on from there, so a token's end and the scan's next byte are one number. *)
let with_placed_token (scanner : scan) ~(kind : token_kind) ~(position : source_position) ~(stop : int) : scan =
  let token = { kind; position; before = scanner.before; end_offset = stop } in
  { scanner with at = stop; tokens = token :: scanner.tokens; before = Same_line }

(* A template's piece, from [scanner.at] (just past its backquote or its
   `}`) to its closing backquote or its next `${`. [start] is where the
   piece's token starts, and where a template that never ends is faulted. *)
let scan_template (src : string) (scanner : scan) (start : scan) (piece : piece) : (scan, fault) result =
  let out = Buffer.create 16 in
  let rec scan i line line_start =
    match byte_at src i with
    | '`' -> Ok (i, line, line_start)
    | '$' when byte_at src (i + 1) = '{' -> Ok (i, line, line_start)
    | '\000' -> Error (fault_at start "a template literal that never ends")
    | '\\' -> ( match add_escape out src scanner i with Ok next -> scan next line line_start | Error fault -> Error fault)
    | '\n' -> Buffer.add_char out '\n'; scan (i + 1) (line + 1) (i + 1)
    | c -> Buffer.add_char out c; scan (i + 1) line line_start
  in
  match scan scanner.at scanner.line scanner.line_start with
  | Error fault -> Error fault
  | Ok (i, line, line_start) ->
    let text = Buffer.contents out in
    let closes = byte_at src i = '`' in
    let piece_end = position_at ~line ~line_start i in
    let kind =
      match (piece, closes) with
      | Head, true -> Template_whole text
      | Head, false -> Template_head (text, piece_end)
      | Middle, true -> Template_tail text
      | Middle, false -> Template_middle (text, piece_end)
    in
    let stop = if closes then i + 1 else i + 2 in
    let made = with_placed_token start ~kind ~position:(position_at ~line:start.line ~line_start:start.line_start start.at) ~stop in
    let open_templates = if closes then made.open_templates else made.depth :: made.open_templates in
    Ok { made with line; line_start; open_templates }

let with_token (scanner : scan) (kind : token_kind) ~(from : int) ~(stop : int) : scan =
  let position = position_at ~line:scanner.line ~line_start:scanner.line_start from in
  with_placed_token scanner ~kind ~position ~stop

(* A `}`: the close of the innermost template substitution when it opened
   at this depth (the template's next piece follows), else a punctuator. *)
let scan_close_brace (src : string) (scanner : scan) : (scan, fault) result =
  match scanner.open_templates with
  | open_depth :: outer when open_depth = scanner.depth ->
    let popped = { scanner with open_templates = outer } in
    scan_template src { popped with at = scanner.at + 1 } popped Middle
  | _ ->
    let made = with_token scanner (Punct "}") ~from:scanner.at ~stop:(scanner.at + 1) in
    Ok { made with depth = max 0 (made.depth - 1) }

(* The source's text from [from] up to [stop]: names, numbers and single
   ASCII characters, so never a cut inside a character. *)
let text_between (src : string) (from : int) (stop : int) : string = String.sub src from (stop - from)

let scan_name (src : string) (scanner : scan) : scan =
  let rec past_name i = if is_name_part (byte_at src i) then past_name (i + 1) else i in
  let stop = past_name scanner.at in
  with_token scanner (Name (text_between src scanner.at stop)) ~from:scanner.at ~stop

(* A hexadecimal number after its `0x`. *)
let scan_hex (src : string) (scanner : scan) : (scan, fault) result =
  let digits_start = scanner.at + 2 in
  let rec read i value = match hex_value (byte_at src i) with Some digit -> read (i + 1) ((value *. 16.0) +. float_of_int digit) | None -> (i, value) in
  let stop, value = read digits_start 0.0 in
  if stop = digits_start then Error (fault_at scanner "a hexadecimal number with no digits")
  else Ok (with_token scanner (Number (value, Integer)) ~from:scanner.at ~stop)

(* A number: digits, then a fraction and an exponent, each if present;
   hexadecimal by scan_hex. Octal and binary numbers, separators, BigInts
   and a name straight after a number are refused. *)
let scan_number (src : string) (scanner : scan) : (scan, fault) result =
  let first = byte_at src scanner.at in
  let next = byte_at src (scanner.at + 1) in
  let rec past_digits i = if is_digit (byte_at src i) then past_digits (i + 1) else i in
  match (first, next) with
  | '0', ('x' | 'X') -> scan_hex src scanner
  | '0', ('0' .. '9' | 'b' | 'B' | 'o' | 'O') -> Error (fault_at scanner "unsupported: an octal or binary number")
  | _ -> (
    let whole_end = past_digits scanner.at in
    let fraction_end, spelling = if byte_at src whole_end = '.' then (past_digits (whole_end + 1), Decimal) else (whole_end, Integer) in
    let number_rest =
      match byte_at src fraction_end with
      | 'e' | 'E' ->
        let digits_start = match byte_at src (fraction_end + 1) with '+' | '-' -> fraction_end + 2 | _ -> fraction_end + 1 in
        if is_digit (byte_at src digits_start) then Ok (past_digits digits_start, Decimal) else Error (fault_at scanner "a number whose exponent has no digits")
      | _ -> Ok (fraction_end, spelling)
    in
    match number_rest with
    | Error fault -> Error fault
    | Ok (stop, spelling) -> (
      let after = byte_at src stop in
      if after = '_' || after = 'n' then Error (fault_at scanner "unsupported: a numeric separator or a BigInt")
      else if is_name_start after then Error (fault_at scanner "a name straight after a number")
      else
        let digits = text_between src scanner.at stop in
        let spelled = if first = '.' then "0" ^ digits else digits in
        match F64.from_str spelled with
        | Ok number -> Ok (with_token scanner (Number (number, spelling)) ~from:scanner.at ~stop)
        | Error _ -> Error (fault_at scanner ("a number that does not read: " ^ digits))))

let punctuators : string list = [ ">>>="; "==="; "!=="; "**="; "..."; "<<="; ">>="; ">>>"; "&&="; "||="; "??="; "=>"; "=="; "!="; "<="; ">="; "&&"; "||"; "??"; "?."; "++"; "--"; "+="; "-="; "*="; "/="; "%="; "**"; "<<"; ">>"; "&="; "|="; "^="; "{"; "("; ")"; "["; "]"; ";"; ","; "<"; ">"; "+"; "-"; "*"; "/"; "%"; "!"; "="; "."; ":"; "?"; "&"; "|"; "^"; "~"; "@"; "#" ]

let scan_punct (src : string) (scanner : scan) : (scan, fault) result =
  let at = scanner.at in
  let starts_here punctuator =
    let length = String.length punctuator in
    let rec matches k = k = length || (src.[at + k] = punctuator.[k] && matches (k + 1)) in
    at + length <= String.length src && matches 0
  in
  match List.find_opt starts_here punctuators with
  | Some punctuator ->
    let made = with_token scanner (Punct punctuator) ~from:at ~stop:(at + String.length punctuator) in
    let depth = if punctuator = "{" then made.depth + 1 else made.depth in
    Ok { made with depth }
  | None -> Error (fault_at scanner ("a character the language has no use for: " ^ text_between src at (at + 1)))

let scan_string (src : string) (scanner : scan) (quote : char) : (scan, fault) result =
  let out = Buffer.create 16 in
  let rec scan i =
    match byte_at src i with
    | c when c = quote -> Ok i
    | '\000' | '\n' -> Error (fault_at scanner "a string that never ends")
    | '\\' -> ( match add_escape out src scanner i with Ok next -> scan next | Error fault -> Error fault)
    | c -> Buffer.add_char out c; scan (i + 1)
  in
  match scan (scanner.at + 1) with
  | Error fault -> Error fault
  | Ok i -> Ok (with_token scanner (Text (Buffer.contents out)) ~from:scanner.at ~stop:(i + 1))

(* One step of the scan, chosen by the byte at [scanner.at] and the one
   after it: a blank or a comment skipped, or one token. *)
let scan_one (src : string) (scanner : scan) : (scan, fault) result =
  let at = scanner.at in
  match (byte_at src at, byte_at src (at + 1)) with
  | '\n', _ -> Ok { scanner with at = at + 1; line = scanner.line + 1; line_start = at + 1; before = New_line }
  | (' ' | '\t' | '\r'), _ -> Ok { scanner with at = at + 1 }
  | '/', '/' -> Ok { scanner with at = line_end src at }
  | '/', '*' -> past_block_comment src scanner
  | '0' .. '9', _ | '.', '0' .. '9' -> scan_number src scanner
  | ('a' .. 'z' | 'A' .. 'Z' | '_' | '$'), _ -> Ok (scan_name src scanner)
  | (('"' | '\'') as quote), _ -> scan_string src scanner quote
  | '`', _ -> scan_template src { scanner with at = at + 1 } scanner Head
  | '}', _ -> scan_close_brace src scanner
  | c, _ when Char.code c >= 128 -> Error (fault_at scanner "unsupported: a non-ASCII character outside a string")
  | _ -> scan_punct src scanner

(* A source of whole UTF-8 characters, with no NUL (byte_at's end): so
   every text cut from it, or built by add_escape, is whole characters. *)
let source_fault (text : string) : fault option =
  if String.contains text '\000' then Some { why = "a NUL byte in the source"; position = { line = 1; column = 1 } }
  else if not (String.is_valid_utf_8 text) then Some { why = "a source that is not UTF-8"; position = { line = 1; column = 1 } }
  else None

let start_scan : scan = { at = 0; line = 1; line_start = 0; depth = 0; open_templates = []; tokens = []; before = New_line }

(* The text's tokens, in order, the last always End; or the first fault. *)
let tokens (text : string) : (token list, fault) result =
  let rec scan (s : scan) =
    if s.at >= String.length text then
      let end_position = position_at ~line:s.line ~line_start:s.line_start s.at in
      Ok (List.rev ({ kind = End; position = end_position; before = New_line; end_offset = s.at } :: s.tokens))
    else match scan_one text s with Ok next -> scan next | Error fault -> Error fault
  in
  match source_fault text with Some fault -> Error fault | None -> scan start_scan

(* The text's tokens as [tokens] gives them, each with the byte its step
   began at and the byte after the step ended: a step is one token, or a run
   of space or a comment (which makes none), so a token's start is where its
   step began (KavaTokens.roc's spans, front_end/kava_tokens.ml). End's span
   is the text's length, twice. *)
let spanned_tokens (text : string) : ((token * int * int) list, fault) result =
  let rec scan (s : scan) spans =
    if s.at >= String.length text then
      let end_position = position_at ~line:s.line ~line_start:s.line_start s.at in
      let ended = { kind = End; position = end_position; before = New_line; end_offset = s.at } in
      Ok (List.rev ((ended, s.at, s.at) :: spans))
    else
      match scan_one text s with
      | Error fault -> Error fault
      | Ok next -> (
        (* A step that made a token put it at the head of the tokens. *)
        match next.tokens with
        | made :: older when older == s.tokens -> scan next ((made, s.at, next.at) :: spans)
        | _ -> scan next spans)
  in
  match source_fault text with Some fault -> Error fault | None -> scan start_scan []
