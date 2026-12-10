(* Cut over from the transpiler's output for js/roc/TokenLines.roc at commit
   a1e3cf0; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc

let header : Rstr.t = "kava-tokens 1"

let hex_digit (digit : int) : int =
(if (U8.is_lt (digit) (10)) then (begin
(U8.plus (48 (* '0' *)) (digit))
end)
else (begin
(U8.minus ((U8.plus (97 (* 'a' *)) (digit))) (10))
end))

let escaped_byte (byte : int) : int Rlist.t =
begin
(if (U8.is_eq (byte) (9 (* '\t' *))) then (begin
(Rlist.of_list [ 92 (* '\\' *); 116 (* 't' *) ])
end)
else ((if (U8.is_eq (byte) (10 (* '\n' *))) then (begin
(Rlist.of_list [ 92 (* '\\' *); 110 (* 'n' *) ])
end)
else ((if (U8.is_eq (byte) (92 (* '\\' *))) then (begin
(Rlist.of_list [ 92 (* '\\' *); 92 (* '\\' *) ])
end)
else ((if (((U8.is_lt (byte) (0x20))) || ((U8.is_eq (byte) (0x7F)))) then (begin
(Rlist.of_list [ 92 (* '\\' *); 120 (* 'x' *); (hex_digit ((U8.div_trunc_by (byte) (16)))); (hex_digit ((U8.rem_by (byte) (16)))) ])
end)
else (begin
(Rlist.of_list [ byte ])
end))))))))
end

let escaped_text (text : Rstr.t) : Rstr.t =
begin
let out = ref (Rlist.empty) in
Rlist.iter ((Rstr.to_utf8 (text))) (fun byte ->
begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 129) *)
(Rlist.concat (!out) ((escaped_byte (byte))));
()
end);

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 131) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash "TokenLines.escaped_text: only ASCII bytes are replaced"))
end

let fault_line (({ why = why; line = line; column = column; _ } : Lexer.fault) : Lexer.fault) : Rstr.t =
begin
let fields = (Rlist.of_list [ "fault"; (U64.to_str (line)); (U64.to_str (column)); (escaped_text (why)) ]) in
(((Rstr.join_with (fields) ("\t"))) ^ "\n")
end

(* port-suspect 8 fragment: written by hand while the module was still generated (Roc line 106) *)
(* TokenLines.f64_bits by hand: an F64's 64 bits as 16 lowercase hex
   digits. The Roc reads them as a U64 (F64.to_bits), which passes the
   port's 63-bit ints for any number from 2 up. *)
let f64_bits (value : float) : Rstr.t = Printf.sprintf "%016Lx" (Int64.bits_of_float value)

let spelling_text (spelling : Lexer.spelling) : Rstr.t =
(match spelling with
| Integer -> ("Integer")
| Decimal -> ("Decimal"))

let kind_fields (kind : Lexer.token_kind) : Rstr.t Rlist.t =
(match kind with
| Number (value, spelling) -> ((Rlist.of_list [ "Number"; (f64_bits (value)); (spelling_text (spelling)) ]))
| Text (text) -> ((Rlist.of_list [ "Text"; (escaped_text (text)) ]))
| Name (text) -> ((Rlist.of_list [ "Name"; (escaped_text (text)) ]))
| Punct (text) -> ((Rlist.of_list [ "Punct"; (escaped_text (text)) ]))
| Template_whole (text) -> ((Rlist.of_list [ "TemplateWhole"; (escaped_text (text)) ]))
| Template_head (text) -> ((Rlist.of_list [ "TemplateHead"; (escaped_text (text)) ]))
| Template_middle (text) -> ((Rlist.of_list [ "TemplateMiddle"; (escaped_text (text)) ]))
| Template_tail (text) -> ((Rlist.of_list [ "TemplateTail"; (escaped_text (text)) ]))
| End -> ((Rlist.of_list [ "End" ])))

let lines_of (text : Rstr.t) : Rstr.t =
begin
(match (Lexer.tokens_of (text)) with
| Ok (tokens) -> (begin
let out = ref (((header) ^ "\n")) in
Rlist.iter (tokens) (fun ({ kind = kind; line = line; column = column; before = before; opens = opens; _ } : Lexer.token) ->
begin
let before_text = (match before with
| Same_line -> ("SameLine")
| New_line -> ("NewLine")) in
let place_fields = (Rlist.of_list [ (U64.to_str (line)); (U64.to_str (column)); before_text; (U64.to_str ((opens : Lexer.token_place).line)); (U64.to_str ((opens : Lexer.token_place).column)) ]) in
let fields = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 65) *)
(Rlist.concat ((kind_fields (kind))) (place_fields)) in
out := (Rstr.concat (!out) (("token\t" ^ ((Rstr.join_with (fields) ("\t"))) ^ "\n")));
()
end);
!out
end)
| Error (fault) -> ((Rstr.concat (((header) ^ "\n")) ((fault_line (fault))))))
end
