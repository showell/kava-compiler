(* Generated from kava/roc/KavaReaderSyntax.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type 'a parsed = { reader : Kava_state.state; parsed : 'a }

type stop = At_statement_end | At_declarator_end | At_element_end | At_close | At_colon | At_clause_end | At_where_end

type is_stopped_argument = 
(* port-suspect 2 anonymous-record-type: named for the record is_stopped takes as argument (Roc line 195) *)
{ stop : stop; first : int }

let keywords : Rstr.t Rlist.t = (Rlist.of_list [ "break"; "case"; "catch"; "class"; "const"; "continue"; "debugger"; "default"; "delete"; "do"; "else"; "export"; "extends"; "false"; "finally"; "for"; "function"; "if"; "import"; "in"; "instanceof"; "let"; "new"; "null"; "of"; "return"; "static"; "super"; "switch"; "this"; "throw"; "true"; "try"; "typeof"; "var"; "void"; "while"; "with"; "yield" ])

let is_keyword (word : Rstr.t) : bool =
(Rlist.contains ~eq:Rstr.is_eq (keywords) (word))

let is_clause_word (kind : Lexer.token_kind) : bool =
(match kind with
| Lexer.Name ("requires") -> (true)
| Lexer.Name ("ensures") -> (true)
| Lexer.Name ("cost") -> (true)
| _ -> (false))

let is_infix_word (word : Rstr.t) : bool =
(Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "in"; "of"; "instanceof" ])) (word))

let is_clause_start (kind : Lexer.token_kind) : bool =
(match kind with
| Lexer.Name (word) -> ((not ((is_infix_word (word)))))
| Lexer.Number (_, _) -> (true)
| Lexer.Text (_) -> (true)
| Lexer.Template_whole (_) -> (true)
| Lexer.Template_head (_) -> (true)
| Lexer.Punct ("!") -> (true)
| Lexer.Punct ("~") -> (true)
| _ -> (false))

let assignments : Rstr.t Rlist.t = (Rlist.of_list [ "+="; "-="; "*="; "/="; "%="; "**="; "<<="; ">>="; ">>>="; "&="; "|="; "^="; "&&="; "||="; "??=" ])

let is_continued (previous : Lexer.token_kind) (next : Lexer.token_kind) : bool =
(match next with
| Lexer.Punct ("++") -> (false)
| Lexer.Punct ("--") -> (false)
| Lexer.Punct ("{") -> (false)
| Lexer.Punct ("!") -> (false)
| Lexer.Punct ("~") -> (false)
| Lexer.Punct (_) -> (true)
| Lexer.Template_whole (_) -> (true)
| Lexer.Template_head (_) -> (true)
| _ -> ((match previous with
| Lexer.Punct (")") -> (false)
| Lexer.Punct ("]") -> (false)
| Lexer.Punct ("}") -> (false)
| Lexer.Punct ("++") -> (false)
| Lexer.Punct ("--") -> (false)
| Lexer.Punct (_) -> (true)
| Lexer.Name (word) -> ((Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "typeof"; "new"; "in"; "of"; "instanceof"; "void"; "delete" ])) (word)))
| _ -> (false))))

let statement_end (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
begin
let current = (Kava_state.token (reader)) in
(if (Kava_state.is_punct (reader) (";")) then (begin
Ok ((Kava_state.advance (reader)))
end)
else ((if (((Kava_state.is_closer ((current : Kava_tokens.spanned).kind))) || ((Equality.break_is_eq ((current : Kava_tokens.spanned).before) (Lexer.New_line)))) then (begin
Ok (reader)
end)
else (begin
Error ((Kava_state.fault_here (reader) (("expected `;` or a line break, found " ^ ((Kava_state.spelling (reader) ((reader : Kava_state.state).at)))))))
end))))
end

let ended_at (reader : Kava_state.state) : Kava_state.return_site_ending =
begin
let last = (Kava_state.previous_token (reader)) in
(if (Lexer.token_kind_is_eq ((last : Kava_tokens.spanned).kind) (Lexer.Punct (";"))) then (begin
Kava_state.Semicolon ((last : Kava_tokens.spanned).end_)
end)
else (begin
Kava_state.No_semicolon ((last : Kava_tokens.spanned).end_)
end))
end

let skip_comma (reader : Kava_state.state) (closer : Rstr.t) : (Kava_state.state, Lexer.fault) result =
(if (Kava_state.is_punct (reader) (",")) then (begin
Ok ((Kava_state.advance (reader)))
end)
else ((if (Kava_state.is_punct (reader) (closer)) then (begin
Ok (reader)
end)
else (begin
Error ((Kava_state.fault_here (reader) (("expected `,` or `" ^ (closer) ^ "`, found " ^ ((Kava_state.spelling (reader) ((reader : Kava_state.state).at)))))))
end))))

let is_stopped (reader : Kava_state.state) (started : is_stopped_argument) : bool =
begin
let current = (Kava_state.token (reader)) in
let previous = ((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind in
let is_past_first = (U64.is_gt ((reader : Kava_state.state).at) ((started).first)) in
let is_broken = (((Equality.break_is_eq ((current : Kava_tokens.spanned).before) (Lexer.New_line))) && ((not ((is_continued (previous) ((current : Kava_tokens.spanned).kind)))))) in
let line_ends = ((is_past_first) && (is_broken)) in
let comma = (Lexer.token_kind_is_eq ((current : Kava_tokens.spanned).kind) (Lexer.Punct (","))) in
let is_body = (((Lexer.token_kind_is_eq ((current : Kava_tokens.spanned).kind) (Lexer.Punct ("{")))) || ((Lexer.token_kind_is_eq ((current : Kava_tokens.spanned).kind) (Lexer.Punct ("=>"))))) in
let clause_ends = (((is_clause_word ((current : Kava_tokens.spanned).kind))) || (is_body)) in
(if (((Kava_state.is_closer ((current : Kava_tokens.spanned).kind))) || ((Lexer.token_kind_is_eq ((current : Kava_tokens.spanned).kind) (Lexer.Punct (";"))))) then (begin
true
end)
else (begin
(match (started).stop with
| At_statement_end -> (line_ends)
| At_declarator_end -> (((comma) || (line_ends)))
| At_element_end -> (comma)
| At_close -> (false)
| At_colon -> ((Lexer.token_kind_is_eq ((current : Kava_tokens.spanned).kind) (Lexer.Punct (":"))))
| At_clause_end -> (clause_ends)
| At_where_end -> (((clause_ends) || (comma))))
end))
end

let is_arrow (reader : Kava_state.state) : bool =
begin
let past = (Kava_state.past_closing (reader) ((reader : Kava_state.state).at)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 228) *)
let after = ((Kava_state.token_at (reader) (past)) : Kava_tokens.spanned).kind in
let is_arrow_head = (fun kind ->
(((Lexer.token_kind_is_eq (kind) (Lexer.Punct ("=>")))) || ((is_clause_word (kind))))) in
(if (is_arrow_head (after)) then (begin
true
end)
else ((if (Lexer.token_kind_is_eq (after) (Lexer.Punct (":"))) then (begin
(match (Kava_types.shape_at ((reader : Kava_state.state).tokens) ((U64.plus (past) (1)))) with
| Ok (read) -> ((is_arrow_head (((Kava_state.token_at (reader) ((read : Kava_types.reading).next)) : Kava_tokens.spanned).kind)))
| Error (_) -> (false))
end)
else (begin
false
end))))
end

let is_ghost_start (kind : Lexer.token_kind) : bool =
(match kind with
| Lexer.Name (word) -> ((not ((is_infix_word (word)))))
| Lexer.Punct ("{") -> (true)
| _ -> (false))

let is_size_start (reader : Kava_state.state) : bool =
begin
let is_named = (match ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> ((not ((is_keyword (word)))))
| _ -> (false)) in
((is_named) && ((Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("(")))))
end

let is_callee_end (
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 264) *)
before : Lexer.token_kind) : bool =
(match before with
| Lexer.Name (word) -> ((((not ((is_keyword (word))))) || ((((Rstr.is_eq (word) ("this"))) || ((Rstr.is_eq (word) ("super")))))))
| Lexer.Punct (")") -> (true)
| Lexer.Punct ("]") -> (true)
| Lexer.Template_whole (_) -> (true)
| Lexer.Template_tail (_) -> (true)
| _ -> (false))

let misplaced_clause (word : Rstr.t) : Rstr.t =
(match word with
| "invariant" -> ("`invariant` goes after a loop's head, or among a class's members")
| "cost" -> ("`cost` goes after a function's parameters or a loop's head")
| _ -> (("`" ^ (word) ^ "` goes between a function's parameters and its body")))
