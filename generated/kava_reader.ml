(* Generated from kava/roc/KavaReader.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let expect_stop : Kava_reader_syntax.stop = Kava_reader_syntax.At_statement_end

(* port-suspect 4 long-function: 45 lines (Roc line 79) *)
let expect_statement (reader : Kava_state.state) : Kava_state.state =
begin
let next = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
(if (((Lexer.token_kind_is_eq (next) (Lexer.Punct ("{")))) || ((not ((Kava_reader_expects.is_expect_start (next)))))) then (begin
(raise (Fault ((Kava_reader_expects.expect_misplaced (reader)))))
end)
else (let follows_semicolon = (((U64.is_eq ((reader : Kava_state.state).at) (0))) || ((Lexer.token_kind_is_eq (((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind) (Lexer.Punct (";"))))) in
let is_joining = (((Lexer.token_kind_is_eq (next) (Lexer.Punct ("(")))) || ((((Lexer.token_kind_is_eq (next) (Lexer.Punct ("[")))) || ((Lexer.token_kind_is_eq (next) (Lexer.Punct ("-"))))))) in
(if ((is_joining) && ((not (follows_semicolon)))) then (begin
let first = (Kava_state.spelling (reader) ((U64.plus ((reader : Kava_state.state).at) (1)))) in
let why = ("an `expect` whose expression starts with " ^ (first) ^ " follows a `;`") in
(raise (Fault ((Kava_state.fault_here (reader) (((why) ^ ": end the statement before it with `;`"))))))
end)
else (let keyword = (reader : Kava_state.state).at in
let word = (Kava_state.token (reader)) in
let read = (or_fault ((Kava_reader_grammar.expression ((Kava_state.advance (reader))) (expect_stop)))) in
let missing = "an `expect` ends with `;`" in
(match (Kava_reader_expects.joined_line (read) ((U64.plus (keyword) (1)))) with
| Ok (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 99) *)
at) -> (begin
let first = (Kava_state.spelling (read) (at)) in
let joins = "reads as part of the `expect` above it" in
let why = ((missing) ^ ": the line starting with " ^ (first) ^ " " ^ (joins)) in
(raise (Fault ((Kava_state.fault_here (({ (read) with at = at } : Kava_state.state)) (why)))))
end)
| Error (Kava_reader_expects.Not_found) -> (();
(if (not ((Kava_state.is_punct (read) (";")))) then (begin
let found = (Kava_state.spelling (read) ((read : Kava_state.state).at)) in
(raise (Fault ((Kava_state.fault_here (read) (((missing) ^ ", not " ^ (found)))))))
end)
else (let ended = (Kava_state.advance (read)) in
let semicolon = (Kava_state.token (read)) in
let span = ({ start = (word : Kava_tokens.spanned).start; end_ = (semicolon : Kava_tokens.spanned).end_; first = ({ line = (word : Kava_tokens.spanned).line; column = (word : Kava_tokens.spanned).column } : Lexer.source_position); past = ({ line = (semicolon : Kava_tokens.spanned).line; column = (U64.plus ((semicolon : Kava_tokens.spanned).column) (1)) } : Lexer.source_position) } : Kava_state.expect_span) in
let expected = ({ keyword = keyword; past = (ended : Kava_state.state).at; span = span } : Kava_state.expected) in
({ (ended) with expects = (Rlist.append ((ended : Kava_state.state).expects) (expected)) } : Kava_state.state)))))))))
end

let program (source : Kava_state.source) : (Kava_state.state, Lexer.fault) result =
(match (begin
let scanned = (or_fault ((Kava_typing_aliases.scanned_in ((source : Kava_state.source).tokens)))) in
let reader = (({ ((Kava_state.start_of (source))) with aliases = (scanned : Kava_typing_aliases.scanned).aliases; alias_starts = (scanned : Kava_typing_aliases.scanned).starts } : Kava_state.state)) in
let rec loop_1 reader =
(if not (Lexer.token_kind_is_eq (((Kava_state.token (reader)) : Kava_tokens.spanned).kind) (Lexer.End)) then (begin
(if (Kava_state.is_punct (reader) ("}")) then (begin
(raise (Fault ((Kava_state.fault_here (reader) ("a `}` that closes nothing")))))
end)
else (let reader = (if (Kava_state.is_word (reader) ("expect")) then (begin
(expect_statement (reader))
end)
else (begin
(or_fault ((Kava_reader_grammar.statement (reader))))
end)) in
(loop_1 (reader))))
end)
else ((or_fault ((Kava_reader_expects.expect_kept_apart (reader))));
reader))
in
loop_1 reader
end) with value -> Ok value | exception Fault error -> Error error)
