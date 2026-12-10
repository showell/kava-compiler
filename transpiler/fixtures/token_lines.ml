(* A fixture for scripts/transpiled_trees.shale, not compiled here: the token
   printer as compiler/token_lines.ml held it before the token oracle
   retired (git show b236a76^:compiler/token_lines.ml), kept as it was.
   The transpiled printer (AstLines) calls its escaped_text, and the
   transpiler refuses TokenLines.fault_line against the hand lexer's fault
   (its line and column are one position), so the harness builds this
   beside the generated modules instead. It goes once the transpiler
   translates TokenLines against the hand lexer. *)

(* Cut over from the transpiler's output for js/roc/TokenLines.roc at commit
   a1e3cf0; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

let header : Rstr.t = "kava-tokens 1"

(* A text as the oracle prints it: a tab, a newline and a backslash as
   `\t`, `\n` and `\\`, any other control byte as `\xhh`, every other byte
   as it is. *)
let escaped_text (text : Rstr.t) : Rstr.t =
  let out = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      match c with
      | '\t' -> Buffer.add_string out "\\t"
      | '\n' -> Buffer.add_string out "\\n"
      | '\\' -> Buffer.add_string out "\\\\"
      | c when Char.code c < 0x20 || Char.code c = 0x7F -> Buffer.add_string out (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char out c)
    text;
  Buffer.contents out

let fault_line ({ why; position = { line; column } } : Lexer.fault) : Rstr.t =
  String.concat "\t" [ "fault"; string_of_int line; string_of_int column; escaped_text why ] ^ "\n"

(* An F64's 64 bits as 16 lowercase hex digits, as Roc's F64.to_bits
   prints them. *)
let f64_bits (value : float) : Rstr.t = Printf.sprintf "%016Lx" (Int64.bits_of_float value)

let spelling_text (spelling : Lexer.spelling) : Rstr.t = match spelling with Integer -> "Integer" | Decimal -> "Decimal"

let kind_fields (kind : Lexer.token_kind) : Rstr.t list =
  match kind with
  | Number (value, spelling) -> [ "Number"; f64_bits value; spelling_text spelling ]
  | Text text -> [ "Text"; escaped_text text ]
  | Name text -> [ "Name"; escaped_text text ]
  | Punct text -> [ "Punct"; escaped_text text ]
  | Template_whole text -> [ "TemplateWhole"; escaped_text text ]
  | Template_head text -> [ "TemplateHead"; escaped_text text ]
  | Template_middle text -> [ "TemplateMiddle"; escaped_text text ]
  | Template_tail text -> [ "TemplateTail"; escaped_text text ]
  | End -> [ "End" ]

(* The oracle's text for a source: its header, then a line a token, or the
   lexer's fault. *)
let lines_of (text : Rstr.t) : Rstr.t =
  let out = Buffer.create 4096 in
  Buffer.add_string out (header ^ "\n");
  (match Lexer.tokens_of text with
   | Ok tokens ->
     Rlist.iter tokens (fun ({ kind; position = { line; column }; before; opens } : Lexer.token) ->
         let before_text = match before with Same_line -> "SameLine" | New_line -> "NewLine" in
         let place_fields = [ string_of_int line; string_of_int column; before_text; string_of_int opens.line; string_of_int opens.column ] in
         Buffer.add_string out ("token\t" ^ String.concat "\t" (kind_fields kind @ place_fields) ^ "\n"))
   | Error fault -> Buffer.add_string out (fault_line fault));
  Buffer.contents out
