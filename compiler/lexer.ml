(* Cut over from the transpiler's output for js/roc/Lexer.roc at commit
   a1e3cf0; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc

type spelling = Integer | Decimal

type token_kind = Number of float * spelling | Text of Rstr.t | Name of Rstr.t | Punct of Rstr.t | Template_whole of Rstr.t | Template_head of Rstr.t | Template_middle of Rstr.t | Template_tail of Rstr.t | End

type break = Same_line | New_line

type token_place = { line : int; column : int }

type token = { kind : token_kind; line : int; column : int; before : break; opens : token_place }

type opening = { kind : token_kind; place : token_place; opens : token_place }

type fault = { why : Rstr.t; line : int; column : int }

type scan = { at : int; line : int; line_start : int; depth : int; open_templates : int Rlist.t; tokens : token Rlist.t; before : break }

type escape = { bytes : int Rlist.t; next : int }

type piece = Head | Middle

let byte_at (src : int Rlist.t) (position : int) : int =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 111) *)
(match (Rlist.get (src) (position)) with Ok value -> value | Error _ -> 0)

let fault_at (scanner : scan) (why : Rstr.t) : fault =
({ why = why; line = (scanner : scan).line; column = (U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 117) *)
(U64.minus ((scanner).at) ((scanner).line_start))) (1)) } : fault)

let is_digit (byte : int) : bool =
(((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))

let is_name_start (byte : int) : bool =
(((((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (122 (* 'z' *)))))) || ((((((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (90 (* 'Z' *)))))) || ((((U8.is_eq (byte) (95 (* '_' *)))) || ((U8.is_eq (byte) (36 (* '$' *)))))))))

let line_end (src : int Rlist.t) (from : int) : int =
begin
let i = ref (from) in
while (((U64.is_lt (!i) ((Rlist.len (src))))) && (not (U8.is_eq ((byte_at (src) (!i))) (10 (* '\n' *))))) do
begin
i := (U64.plus (!i) (1));
()
end
done;
!i
end

let past_block_comment (src : int Rlist.t) (scanner : scan) : (scan, fault) result =
begin
let i = ref ((U64.plus ((scanner).at) (2))) in
let line = ref ((scanner : scan).line) in
let line_start = ref ((scanner).line_start) in
let before = ref ((scanner : scan).before) in
while (((U64.is_lt (!i) ((Rlist.len (src))))) && ((not ((((U8.is_eq ((byte_at (src) (!i))) (42 (* '*' *)))) && ((U8.is_eq ((byte_at (src) ((U64.plus (!i) (1))))) (47 (* '/' *))))))))) do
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
(if (U64.is_gte (!i) ((Rlist.len (src)))) then (begin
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

let utf8_of (code : int) : int Rlist.t =
(if (U32.is_lt (code) (0x80)) then (begin
(Rlist.of_list [ (U32.to_u8_wrap (code)) ])
end)
else ((if (U32.is_lt (code) (0x800)) then (begin
(Rlist.of_list [ (U32.to_u8_wrap ((U32.plus (0xC0) ((U32.div_trunc_by (code) (64)))))); (U32.to_u8_wrap ((U32.plus (0x80) ((U32.rem_by (code) (64)))))) ])
end)
else (begin
(Rlist.of_list [ (U32.to_u8_wrap ((U32.plus (0xE0) ((U32.div_trunc_by (code) (4096)))))); (U32.to_u8_wrap ((U32.plus (0x80) ((U32.rem_by ((U32.div_trunc_by (code) (64))) (64)))))); (U32.to_u8_wrap ((U32.plus (0x80) ((U32.rem_by (code) (64)))))) ])
end))))

let unicode_escape (src : int Rlist.t) (scanner : scan) (at : int) : (escape, fault) result =
begin
let code = ref (0) in
let ok = ref (true) in
Rlist.iter ((Rlist.of_list [ 2; 3; 4; 5 ])) (fun k ->
begin
let digit = (hex_value ((byte_at (src) ((U64.plus (at) (k)))))) in
(if (U8.is_gt (digit) (15)) then (begin
ok := false;
()
end)
else (begin
code := (U32.plus ((U32.times (!code) (16))) ((U8.to_u32 (digit))));
()
end))
end);
(if (not (!ok)) then (begin
Error ((fault_at (scanner) ("unsupported: a \\u escape other than four hexadecimal digits")))
end)
else ((if (((U32.is_gte (!code) (0xD800))) && ((U32.is_lte (!code) (0xDFFF)))) then (begin
Error ((fault_at (scanner) ("unsupported: a \\u escape of half a surrogate pair")))
end)
else (begin
Ok (({ bytes = (utf8_of (!code)); next = (U64.plus (at) (6)) } : escape))
end))))
end

let escape_at (src : int Rlist.t) (scanner : scan) (at : int) : (escape, fault) result =
begin
let byte = (byte_at (src) ((U64.plus (at) (1)))) in
let simple = (fun single ->
Ok (({ bytes = (Rlist.of_list [ single ]); next = (U64.plus (at) (2)) } : escape))) in
(match byte with
| 110 (* 'n' *) -> ((simple (10 (* '\n' *))))
| 116 (* 't' *) -> ((simple (9 (* '\t' *))))
| 114 (* 'r' *) -> ((simple (13 (* '\r' *))))
| 98 (* 'b' *) -> ((simple (8)))
| 102 (* 'f' *) -> ((simple (12)))
| 118 (* 'v' *) -> ((simple (11)))
| 48 (* '0' *) -> ((if (is_digit ((byte_at (src) ((U64.plus (at) (2)))))) then (begin
Error ((fault_at (scanner) ("unsupported: an octal escape")))
end)
else (begin
(simple (0))
end)))
| 120 (* 'x' *) -> (begin
let high = (hex_value ((byte_at (src) ((U64.plus (at) (2)))))) in
let low = (hex_value ((byte_at (src) ((U64.plus (at) (3)))))) in
(if (((U8.is_gt (high) (15))) || ((U8.is_gt (low) (15)))) then (begin
Error ((fault_at (scanner) ("a \\x escape without two hexadecimal digits")))
end)
else (begin
Ok (({ bytes = (utf8_of ((U32.plus ((U32.times ((U8.to_u32 (high))) (16))) ((U8.to_u32 (low)))))); next = (U64.plus (at) (4)) } : escape))
end))
end)
| 117 (* 'u' *) -> ((unicode_escape (src) (scanner) (at)))
| 10 (* '\n' *) -> (Ok (({ bytes = Rlist.empty; next = (U64.plus (at) (2)) } : escape)))
| _ -> ((if (U8.is_eq (byte) (0)) then (begin
Error ((fault_at (scanner) ("a string that never ends")))
end)
else (begin
(simple (byte))
end))))
end

let with_opening_token (scanner : scan) (({ kind = kind; place = place; opens = opens; _ } : opening) : opening) : scan =
begin
let token = ({ kind = kind; line = (place : token_place).line; column = (place : token_place).column; before = (scanner : scan).before; opens = opens } : token) in
({ (scanner) with tokens = (Rlist.append ((scanner).tokens) (token)); before = Same_line } : scan)
end

(* port-suspect 4 long-function: 67 lines (Roc line 449) *)
let scan_template (src : int Rlist.t) (scanner : scan) (start : scan) (piece : piece) : (scan, fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 449) *)
let exception Early_return of (scan, fault) result in
try
begin
let i = ref ((scanner).at) in
let out = ref (Rlist.empty) in
let line = ref ((scanner : scan).line) in
let line_start = ref ((scanner).line_start) in
while ((not (U8.is_eq ((byte_at (src) (!i))) (96 (* '`' *)))) && ((not ((((U8.is_eq ((byte_at (src) (!i))) (36 (* '$' *)))) && ((U8.is_eq ((byte_at (src) ((U64.plus (!i) (1))))) (123 (* '{' *))))))))) do
begin
let byte = (byte_at (src) (!i)) in
(if (U8.is_eq (byte) (0)) then (begin
raise (Early_return (Error ((fault_at (start) ("a template literal that never ends")))))
end)
else ((if (U8.is_eq (byte) (92 (* '\\' *))) then (begin
let escaped = (match (escape_at (src) (scanner) (!i)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 465) *)
(Rlist.concat (!out) ((escaped).bytes));
i := (escaped).next;
()
end)
else (begin
(if (U8.is_eq (byte) (10 (* '\n' *))) then (begin
line := (U64.plus (!line) (1));
line_start := (U64.plus (!i) (1));
()
end));
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 472) *)
(Rlist.append (!out) (byte));
i := (U64.plus (!i) (1));
()
end))))
end
done;
let text = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 476) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash "Lexer.scan_template: escapes write whole characters")) in
let closes = (U8.is_eq ((byte_at (src) (!i))) (96 (* '`' *))) in
let kind = (match piece with
| Head -> ((if closes then (begin
Template_whole (text)
end)
else (begin
Template_head (text)
end)))
| Middle -> ((if closes then (begin
Template_tail (text)
end)
else (begin
Template_middle (text)
end)))) in
let made = (with_opening_token (start) (({ kind = kind; place = ({ line = (start : scan).line; column = (U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 494) *)
(U64.minus ((start).at) ((start).line_start))) (1)) } : token_place); opens = ({ line = !line; column = (U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 495) *)
(U64.minus (!i) (!line_start))) (1)) } : token_place) } : opening))) in
let opened = (if closes then (begin
(made).open_templates
end)
else (begin
(Rlist.append ((made).open_templates) ((made).depth))
end)) in
let after = (if closes then (begin
(U64.plus (!i) (1))
end)
else (begin
(U64.plus (!i) (2))
end)) in
Ok (({ (made) with at = after; line = !line; line_start = !line_start; open_templates = opened } : scan))
end
with Early_return value -> value

let with_token (scanner : scan) (kind : token_kind) (from : int) : scan =
begin
let place = ({ line = (scanner : scan).line; column = (U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 214) *)
(U64.minus (from) ((scanner).line_start))) (1)) } : token_place) in
(with_opening_token (scanner) (({ kind = kind; place = place; opens = place } : opening)))
end

let scan_close_brace (src : int Rlist.t) (scanner : scan) : (scan, fault) result =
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

let text_between (src : int Rlist.t) (from : int) (
(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 236) *)
to_ : int) : Rstr.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 236) *)
(match (Rstr.from_utf8 ((Rlist.sublist (src) ~start:(from) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 237) *)
(U64.minus (to_) (from)))))) with Ok value -> value | Error _ -> (Crash.crash "Lexer.text_between: a cut inside a character"))

let scan_name (src : int Rlist.t) (scanner : scan) : scan =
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

let scan_hex (src : int Rlist.t) (scanner : scan) : (scan, fault) result =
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
let scan_number (src : int Rlist.t) (scanner : scan) : (scan, fault) result =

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

let punctuators : Rstr.t Rlist.t = (Rlist.of_list [ ">>>="; "==="; "!=="; "**="; "..."; "<<="; ">>="; ">>>"; "&&="; "||="; "??="; "=>"; "=="; "!="; "<="; ">="; "&&"; "||"; "??"; "?."; "++"; "--"; "+="; "-="; "*="; "/="; "%="; "**"; "<<"; ">>"; "&="; "|="; "^="; "{"; "("; ")"; "["; "]"; ";"; ","; "<"; ">"; "+"; "-"; "*"; "/"; "%"; "!"; "="; "."; ":"; "?"; "&"; "|"; "^"; "~"; "@"; "#" ])

let scan_punct (src : int Rlist.t) (scanner : scan) : (scan, fault) result =
begin
let rest = (Rlist.sublist (src) ~start:((scanner).at) ~len:(4)) in
(match (Rlist.find_first (punctuators) ((fun punctuator ->
(Rlist.starts_with ~eq:U8.is_eq (rest) ((Rstr.to_utf8 (punctuator))))))) with
| Ok (punctuator) -> (begin
let from = (scanner).at in
let made = (with_token (scanner) (Punct (punctuator)) (from)) in
let opened = (if (Rstr.is_eq (punctuator) ("{")) then (begin
(U64.plus ((made).depth) (1))
end)
else (begin
(made).depth
end)) in
Ok (({ (made) with at = (U64.plus (from) ((Rstr.count_utf8_bytes (punctuator)))); depth = opened } : scan))
end)
| Error (No_match) -> (Error ((fault_at (scanner) (("a character the language has no use for: " ^ ((text_between (src) ((scanner).at) ((U64.plus ((scanner).at) (1)))))))))))
end

let scan_string (src : int Rlist.t) (scanner : scan) (quote : int) : (scan, fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 422) *)
let exception Early_return of (scan, fault) result in
try
begin
let i = ref ((U64.plus ((scanner).at) (1))) in
let out = ref (Rlist.empty) in
while not (U8.is_eq ((byte_at (src) (!i))) (quote)) do
begin
let byte = (byte_at (src) (!i)) in
(if (((U8.is_eq (byte) (0))) || ((U8.is_eq (byte) (10 (* '\n' *))))) then (begin
raise (Early_return (Error ((fault_at (scanner) ("a string that never ends")))))
end)
else ((if (U8.is_eq (byte) (92 (* '\\' *))) then (begin
let escaped = (match (escape_at (src) (scanner) (!i)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 431) *)
(Rlist.concat (!out) ((escaped).bytes));
i := (escaped).next;
()
end)
else (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 434) *)
(Rlist.append (!out) (byte));
i := (U64.plus (!i) (1));
()
end))))
end
done;
let text = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 438) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash "Lexer.scan_string: escapes write whole characters")) in
Ok (({ ((with_token (scanner) (Text (text)) ((scanner).at))) with at = (U64.plus (!i) (1)) } : scan))
end
with Early_return value -> value

let scan_one (src : int Rlist.t) (scanner : scan) : (scan, fault) result =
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

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 78) *)
let exception Early_return of (token Rlist.t, fault) result in
try
begin
let src = (Rstr.to_utf8 (text)) in
(if (Rlist.contains ~eq:U8.is_eq (src) (0)) then (begin
raise (Early_return (Error (({ why = "a NUL byte in the source"; line = 1; column = 1 } : fault))))
end));
let s = ref (({ at = 0; line = 1; line_start = 0; depth = 0; open_templates = Rlist.empty; tokens = Rlist.empty; before = New_line } : scan)) in
while (U64.is_lt ((!s).at) ((Rlist.len (src)))) do
begin
s := (match (scan_one (src) (!s)) with Ok value -> value | Error error -> raise (Early_return (Error error)));
()
end
done;
let end_place = ({ line = (!s : scan).line; column = (U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 99) *)
(U64.minus ((!s).at) ((!s).line_start))) (1)) } : token_place) in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 100) *)
let end_ = ({ kind = End; line = (end_place : token_place).line; column = (end_place : token_place).column; before = New_line; opens = end_place } : token) in
Ok ((Rlist.append ((!s).tokens) (end_)))
end
with Early_return value -> value
