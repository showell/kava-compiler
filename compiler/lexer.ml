(* Cut over from the transpiler's output for js/roc/Lexer.roc at commit
   a1e3cf0; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc

type spelling = Integer | Decimal

type token_kind = Number of float * spelling | Text of Rstr.t | Name of Rstr.t | Punct of Rstr.t | Template_whole of Rstr.t | Template_head of Rstr.t | Template_middle of Rstr.t | Template_tail of Rstr.t | End

type break = Same_line | New_line

(* Where something starts in the source: its line and its column, each
   counted from 1. Ast's Where is this type: port/cut_over_shapes.txt. *)
type source_position = { line : int; column : int }

type token = { kind : token_kind; position : source_position; before : break; opens : source_position }

type fault = { why : Rstr.t; position : source_position }

type scan = { at : int; line : int; line_start : int; depth : int; open_templates : int Rlist.t; tokens : token Rlist.t; before : break }

type piece = Head | Middle

(* The source's byte at [position], or 0 past its end: the scans stop on 0,
   and tokens_of refuses a source that holds one. *)
let byte_at (src : string) (position : int) : int =
  if position < String.length src then Char.code src.[position] else 0

(* The position of byte [at] on the line that starts at byte [line_start]:
   the one home of the column rule. [at] is never before [line_start], so
   the checked subtraction never crashes. *)
let position_at ~(line : int) ~(line_start : int) (at : int) : source_position =
  { line; column = U64.plus (U64.minus at line_start) 1 }

let fault_at (scanner : scan) (why : Rstr.t) : fault =
  { why; position = position_at ~line:scanner.line ~line_start:scanner.line_start scanner.at }

let is_digit (byte : int) : bool =
(((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))

let is_name_start (byte : int) : bool =
(((((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (122 (* 'z' *)))))) || ((((((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (90 (* 'Z' *)))))) || ((((U8.is_eq (byte) (95 (* '_' *)))) || ((U8.is_eq (byte) (36 (* '$' *)))))))))

let line_end (src : string) (from : int) : int =
begin
let i = ref (from) in
while (((U64.is_lt (!i) ((String.length src)))) && (not (U8.is_eq ((byte_at (src) (!i))) (10 (* '\n' *))))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
!i
end

let past_block_comment (src : string) (scanner : scan) : (scan, fault) result =
begin
let i = ref ((U64.plus ((scanner).at) (2))) in
let line = ref ((scanner : scan).line) in
let line_start = ref ((scanner).line_start) in
let before = ref ((scanner : scan).before) in
while (((U64.is_lt (!i) ((String.length src)))) && ((not ((((U8.is_eq ((byte_at (src) (!i))) (42 (* '*' *)))) && ((U8.is_eq ((byte_at (src) ((U64.plus (!i) (1))))) (47 (* '/' *))))))))) do
begin
(if (U8.is_eq ((byte_at (src) (!i))) (10 (* '\n' *))) then (begin
line := (U64.plus (!line) (1));
line_start := (U64.plus (!i) (1));
before := New_line;
()
end));
i := (U64.plus (!i) (1));
()
end
done;
(if (U64.is_gte (!i) ((String.length src))) then (begin
Error ((fault_at (scanner) ("a comment that never ends")))
end)
else (begin
Ok (({ (scanner) with at = (U64.plus (!i) (2)); line = !line; line_start = !line_start; before = !before } : scan))
end))
end

let hex_value (byte : int) : int =
(if (is_digit (byte)) then (begin
(U8.minus (byte) (48 (* '0' *)))
end)
else ((if (((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (102 (* 'f' *))))) then (begin
(U8.plus ((U8.minus (byte) (97 (* 'a' *)))) (10))
end)
else ((if (((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (70 (* 'F' *))))) then (begin
(U8.plus ((U8.minus (byte) (65 (* 'A' *)))) (10))
end)
else (begin
16
end))))))

(* The escape whose backslash is at [at], its bytes added to [out]: the
   index just past it, or its fault. A \x or \u escape adds its character's
   UTF-8 bytes; any other byte after the backslash stands for itself, so
   what [out] holds is always whole characters. *)
let add_escape (out : Buffer.t) (src : string) (scanner : scan) (at : int) : (int, fault) result =
  let add_byte byte = Buffer.add_char out (Char.chr byte); Ok (at + 2) in
  let add_character code next = Buffer.add_utf_8_uchar out (Uchar.of_int code); Ok next in
  match byte_at src (at + 1) with
  | 110 (* 'n' *) -> add_byte 10
  | 116 (* 't' *) -> add_byte 9
  | 114 (* 'r' *) -> add_byte 13
  | 98 (* 'b' *) -> add_byte 8
  | 102 (* 'f' *) -> add_byte 12
  | 118 (* 'v' *) -> add_byte 11
  | 48 (* '0' *) -> if is_digit (byte_at src (at + 2)) then Error (fault_at scanner "unsupported: an octal escape") else add_byte 0
  | 120 (* 'x' *) ->
    let high = hex_value (byte_at src (at + 2)) and low = hex_value (byte_at src (at + 3)) in
    if high > 15 || low > 15 then Error (fault_at scanner "a \\x escape without two hexadecimal digits")
    else add_character ((high * 16) + low) (at + 4)
  | 117 (* 'u' *) ->
    let digits = List.map (fun k -> hex_value (byte_at src (at + k))) [ 2; 3; 4; 5 ] in
    if List.exists (fun digit -> digit > 15) digits then Error (fault_at scanner "unsupported: a \\u escape other than four hexadecimal digits")
    else
      let code = List.fold_left (fun code digit -> (code * 16) + digit) 0 digits in
      if code >= 0xD800 && code <= 0xDFFF then Error (fault_at scanner "unsupported: a \\u escape of half a surrogate pair")
      else add_character code (at + 6)
  | 10 (* '\n' *) -> Ok (at + 2)
  | 0 -> Error (fault_at scanner "a string that never ends")
  | byte -> add_byte byte

let with_opening_token (scanner : scan) ~(kind : token_kind) ~(position : source_position) ~(opens : source_position) : scan =
  let token = { kind; position; before = scanner.before; opens } in
  { scanner with tokens = Rlist.append scanner.tokens token; before = Same_line }

(* A template's piece, from [scanner.at] (just past its backquote or its
   `}`) to its closing backquote or its next `${`. [start] is where the
   piece's token starts, and where a template that never ends is faulted. *)
let scan_template (src : string) (scanner : scan) (start : scan) (piece : piece) : (scan, fault) result =
  let out = Buffer.create 16 in
  let rec scan i line line_start =
    let byte = byte_at src i in
    if byte = 96 (* '`' *) || (byte = 36 (* '$' *) && byte_at src (i + 1) = 123 (* '{' *)) then Ok (i, line, line_start)
    else if byte = 0 then Error (fault_at start "a template literal that never ends")
    else if byte = 92 (* '\\' *) then (match add_escape out src scanner i with Ok next -> scan next line line_start | Error fault -> Error fault)
    else begin
      Buffer.add_char out (Char.chr byte);
      if byte = 10 (* '\n' *) then scan (i + 1) (line + 1) (i + 1) else scan (i + 1) line line_start
    end
  in
  match scan scanner.at scanner.line scanner.line_start with
  | Error fault -> Error fault
  | Ok (i, line, line_start) ->
    let text = Buffer.contents out in
    let closes = byte_at src i = 96 (* '`' *) in
    let kind =
      match (piece, closes) with
      | Head, true -> Template_whole text
      | Head, false -> Template_head text
      | Middle, true -> Template_tail text
      | Middle, false -> Template_middle text
    in
    let made =
      with_opening_token start ~kind
        ~position:(position_at ~line:start.line ~line_start:start.line_start start.at)
        ~opens:(position_at ~line ~line_start i)
    in
    let open_templates = if closes then made.open_templates else Rlist.append made.open_templates made.depth in
    Ok { made with at = (if closes then i + 1 else i + 2); line; line_start; open_templates }

let with_token (scanner : scan) (kind : token_kind) (from : int) : scan =
  let position = position_at ~line:scanner.line ~line_start:scanner.line_start from in
  with_opening_token scanner ~kind ~position ~opens:position

let scan_close_brace (src : string) (scanner : scan) : (scan, fault) result =
begin
let closes_substitution = (match (Rlist.last ((scanner).open_templates)) with
| Ok (open_depth) -> ((U64.is_eq (open_depth) ((scanner).depth)))
| Error (List_was_empty) -> (false)) in
(if closes_substitution then (begin
let popped = ({ (scanner) with open_templates = (Rlist.drop_last ((scanner).open_templates) (1)) } : scan) in
(scan_template (src) (({ (popped) with at = (U64.plus ((scanner).at) (1)) } : scan)) (popped) (Middle))
end)
else (begin
let from = (scanner).at in
let made = (with_token (scanner) (Punct ("}")) (from)) in
Ok (({ (made) with at = (U64.plus (from) (1)); depth = (U64.minus_saturated ((made).depth) (1)) } : scan))
end))
end

let is_name_part (byte : int) : bool =
(((is_name_start (byte))) || ((is_digit (byte))))

(* The source's text from [from] up to [stop]: names, numbers and single
   ASCII characters, so never a cut inside a character. *)
let text_between (src : string) (from : int) (stop : int) : Rstr.t = String.sub src from (stop - from)

let scan_name (src : string) (scanner : scan) : scan =
begin
let i = ref ((scanner).at) in
while (is_name_part ((byte_at (src) (!i)))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
({ ((with_token (scanner) (Name ((text_between (src) ((scanner).at) (!i)))) ((scanner).at))) with at = !i } : scan)
end

let scan_hex (src : string) (scanner : scan) : (scan, fault) result =
begin
let i = ref ((U64.plus ((scanner).at) (2))) in
let value = ref (0.0) in
while (U8.is_lt ((hex_value ((byte_at (src) (!i))))) (16)) do
begin
value := (F64.plus ((F64.times (!value) (16.0))) ((U8.to_f64 ((hex_value ((byte_at (src) (!i))))))));
i := (U64.plus (!i) (1));
()
end
done;
(if (U64.is_eq (!i) ((U64.plus ((scanner).at) (2)))) then (begin
Error ((fault_at (scanner) ("a hexadecimal number with no digits")))
end)
else (begin
Ok (({ ((with_token (scanner) (Number (!value, Integer)) ((scanner).at))) with at = !i } : scan))
end))
end

(* port-suspect 4 long-function: 58 lines (Roc line 254) *)
let scan_number (src : string) (scanner : scan) : (scan, fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 254) *)
let exception Early_return of (scan, fault) result in
try
begin
let byte = (byte_at (src) ((scanner).at)) in
let next = (byte_at (src) ((U64.plus ((scanner).at) (1)))) in
(if (((U8.is_eq (byte) (48 (* '0' *)))) && ((((U8.is_eq (next) (120 (* 'x' *)))) || ((U8.is_eq (next) (88 (* 'X' *))))))) then (begin
(scan_hex (src) (scanner))
end)
else ((if (((U8.is_eq (byte) (48 (* '0' *)))) && ((((is_digit (next))) || ((((U8.is_eq (next) (98 (* 'b' *)))) || ((((U8.is_eq (next) (66 (* 'B' *)))) || ((((U8.is_eq (next) (111 (* 'o' *)))) || ((U8.is_eq (next) (79 (* 'O' *))))))))))))) then (begin
Error ((fault_at (scanner) ("unsupported: an octal or binary number")))
end)
else (begin
let i = ref ((scanner).at) in
let spelling = ref (Integer) in
while (is_digit ((byte_at (src) (!i)))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
(if (U8.is_eq ((byte_at (src) (!i))) (46 (* '.' *))) then (begin
spelling := Decimal;
i := (U64.plus (!i) (1));
while (is_digit ((byte_at (src) (!i)))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
()
end));
let exponent_mark = (byte_at (src) (!i)) in
(if (((U8.is_eq (exponent_mark) (101 (* 'e' *)))) || ((U8.is_eq (exponent_mark) (69 (* 'E' *))))) then (begin
spelling := Decimal;
i := (U64.plus (!i) (1));
let sign = (byte_at (src) (!i)) in
(if (((U8.is_eq (sign) (43 (* '+' *)))) || ((U8.is_eq (sign) (45 (* '-' *))))) then (begin
i := (U64.plus (!i) (1));
()
end));
(if (not ((is_digit ((byte_at (src) (!i)))))) then (begin
raise (Early_return (Error ((fault_at (scanner) ("a number whose exponent has no digits")))))
end));
while (is_digit ((byte_at (src) (!i)))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
()
end));
let after = (byte_at (src) (!i)) in
(if (((U8.is_eq (after) (95 (* '_' *)))) || ((U8.is_eq (after) (110 (* 'n' *))))) then (begin
Error ((fault_at (scanner) ("unsupported: a numeric separator or a BigInt")))
end)
else ((if (is_name_start (after)) then (begin
Error ((fault_at (scanner) ("a name straight after a number")))
end)
else (begin
let digits = (text_between (src) ((scanner).at) (!i)) in
let spelled = (if (U8.is_eq (byte) (46 (* '.' *))) then (begin
("0" ^ (digits))
end)
else (begin
digits
end)) in
(match (F64.from_str (spelled)) with
| Ok (number) -> (Ok (({ ((with_token (scanner) (Number (number, !spelling)) ((scanner).at))) with at = !i } : scan)))
| Error (_) -> (Error ((fault_at (scanner) (("a number that does not read: " ^ (digits)))))))
end))))
end))))
end
with Early_return value -> value

let punctuators : Rstr.t list = [ ">>>="; "==="; "!=="; "**="; "..."; "<<="; ">>="; ">>>"; "&&="; "||="; "??="; "=>"; "=="; "!="; "<="; ">="; "&&"; "||"; "??"; "?."; "++"; "--"; "+="; "-="; "*="; "/="; "%="; "**"; "<<"; ">>"; "&="; "|="; "^="; "{"; "("; ")"; "["; "]"; ";"; ","; "<"; ">"; "+"; "-"; "*"; "/"; "%"; "!"; "="; "."; ":"; "?"; "&"; "|"; "^"; "~"; "@"; "#" ]

let scan_punct (src : string) (scanner : scan) : (scan, fault) result =
  let at = scanner.at in
  let starts_here punctuator =
    let length = String.length punctuator in
    let rec matches k = k = length || (src.[at + k] = punctuator.[k] && matches (k + 1)) in
    at + length <= String.length src && matches 0
  in
  match List.find_opt starts_here punctuators with
  | Some punctuator ->
    let made = with_token scanner (Punct punctuator) at in
    let depth = if punctuator = "{" then made.depth + 1 else made.depth in
    Ok { made with at = at + String.length punctuator; depth }
  | None -> Error (fault_at scanner ("a character the language has no use for: " ^ text_between src at (at + 1)))

let scan_string (src : string) (scanner : scan) (quote : int) : (scan, fault) result =
  let out = Buffer.create 16 in
  let rec scan i =
    let byte = byte_at src i in
    if byte = quote then Ok i
    else if byte = 0 || byte = 10 (* '\n' *) then Error (fault_at scanner "a string that never ends")
    else if byte = 92 (* '\\' *) then (match add_escape out src scanner i with Ok next -> scan next | Error fault -> Error fault)
    else (Buffer.add_char out (Char.chr byte); scan (i + 1))
  in
  match scan (scanner.at + 1) with
  | Error fault -> Error fault
  | Ok i -> Ok { (with_token scanner (Text (Buffer.contents out)) scanner.at) with at = i + 1 }

let scan_one (src : string) (scanner : scan) : (scan, fault) result =
begin
let byte = (byte_at (src) ((scanner).at)) in
let next = (byte_at (src) ((U64.plus ((scanner).at) (1)))) in
(if (U8.is_eq (byte) (10 (* '\n' *))) then (begin
Ok (({ (scanner) with at = (U64.plus ((scanner).at) (1)); line = (U64.plus ((scanner : scan).line) (1)); line_start = (U64.plus ((scanner).at) (1)); before = New_line } : scan))
end)
else ((if (((U8.is_eq (byte) (32 (* ' ' *)))) || ((((U8.is_eq (byte) (9 (* '\t' *)))) || ((U8.is_eq (byte) (13 (* '\r' *))))))) then (begin
Ok (({ (scanner) with at = (U64.plus ((scanner).at) (1)) } : scan))
end)
else ((if (((U8.is_eq (byte) (47 (* '/' *)))) && ((U8.is_eq (next) (47 (* '/' *))))) then (begin
Ok (({ (scanner) with at = (line_end (src) ((scanner).at)) } : scan))
end)
else ((if (((U8.is_eq (byte) (47 (* '/' *)))) && ((U8.is_eq (next) (42 (* '*' *))))) then (begin
(past_block_comment (src) (scanner))
end)
else ((if (((is_digit (byte))) || ((((U8.is_eq (byte) (46 (* '.' *)))) && ((is_digit (next)))))) then (begin
(scan_number (src) (scanner))
end)
else ((if (is_name_start (byte)) then (begin
Ok ((scan_name (src) (scanner)))
end)
else ((if (((U8.is_eq (byte) (34 (* '"' *)))) || ((U8.is_eq (byte) (39 (* '\'' *))))) then (begin
(scan_string (src) (scanner) (byte))
end)
else ((if (U8.is_eq (byte) (96 (* '`' *))) then (begin
(scan_template (src) (({ (scanner) with at = (U64.plus ((scanner).at) (1)) } : scan)) (scanner) (Head))
end)
else ((if (U8.is_eq (byte) (125 (* '}' *))) then (begin
(scan_close_brace (src) (scanner))
end)
else ((if (U8.is_gte (byte) (128)) then (begin
Error ((fault_at (scanner) ("unsupported: a non-ASCII character outside a string")))
end)
else (begin
(scan_punct (src) (scanner))
end))))))))))))))))))))
end

let tokens_of (text : Rstr.t) : (token Rlist.t, fault) result =
  let rec scan (s : scan) =
    if s.at >= String.length text then
      let end_position = position_at ~line:s.line ~line_start:s.line_start s.at in
      Ok (Rlist.append s.tokens { kind = End; position = end_position; before = New_line; opens = end_position })
    else match scan_one text s with Ok next -> scan next | Error fault -> Error fault
  in
  (* A source of whole UTF-8 characters, with no NUL (byte_at's end): so
     every text cut from it, or built by add_escape, is whole characters. *)
  if String.contains text '\000' then Error { why = "a NUL byte in the source"; position = { line = 1; column = 1 } }
  else if not (String.is_valid_utf_8 text) then Error { why = "a source that is not UTF-8"; position = { line = 1; column = 1 } }
  else scan { at = 0; line = 1; line_start = 0; depth = 0; open_templates = Rlist.empty; tokens = Rlist.empty; before = New_line }

(* Roc's derived equality for the token kinds, which the parser compares;
   moved here from generated/equality.ml when the parser layer was cut over. *)
let rec token_kind_is_eq (a : token_kind) (b : token_kind) =
match (a, b) with
| Number (x1, x2), Number (y1, y2) -> F64.is_eq x1 y1 && spelling_is_eq x2 y2
| Text (x1), Text (y1) -> Rstr.is_eq x1 y1
| Name (x1), Name (y1) -> Rstr.is_eq x1 y1
| Punct (x1), Punct (y1) -> Rstr.is_eq x1 y1
| Template_whole (x1), Template_whole (y1) -> Rstr.is_eq x1 y1
| Template_head (x1), Template_head (y1) -> Rstr.is_eq x1 y1
| Template_middle (x1), Template_middle (y1) -> Rstr.is_eq x1 y1
| Template_tail (x1), Template_tail (y1) -> Rstr.is_eq x1 y1
| End, End -> true
| _ -> false

and break_is_eq (a : break) (b : break) =
match (a, b) with
| Same_line, Same_line -> true
| New_line, New_line -> true
| _ -> false

and spelling_is_eq (a : spelling) (b : spelling) =
match (a, b) with
| Integer, Integer -> true
| Decimal, Decimal -> true
| _ -> false
