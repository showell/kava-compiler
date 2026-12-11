(* Generated from kava/roc/KavaReaderUses.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type bound_name_result = 
(* port-suspect 2 anonymous-record-type: named for the record bound_name takes as result (Roc line 158) *)
{ reader : Kava_state.state; name : Rstr.t }

type with_site_called_grown_grown_by_uncharged = 
(* port-suspect 2 anonymous-union-type: named for the union with_site builds (Roc line 28) *)
Called of Rstr.t | Grown of Rstr.t | Grown_by of Rstr.t | Uncharged

let is_statement_start (previous : Lexer.token_kind) (
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 75) *)
before : Lexer.break) : bool =
(match previous with
| Lexer.Punct (";") -> (true)
| Lexer.Punct ("{") -> (true)
| Lexer.Punct ("}") -> (true)
| Lexer.Punct (")") -> (true)
| Lexer.Name ("else") -> (true)
| Lexer.Name ("do") -> (true)
| Lexer.Punct ("]") -> ((Equality.break_is_eq (before) (Lexer.New_line)))
| Lexer.Name (_) -> ((Equality.break_is_eq (before) (Lexer.New_line)))
| Lexer.Number (_, _) -> ((Equality.break_is_eq (before) (Lexer.New_line)))
| Lexer.Text (_) -> ((Equality.break_is_eq (before) (Lexer.New_line)))
| _ -> (false))

let with_charged (reader : Kava_state.state) (kind : Kava_state.charged_site_kind) : Kava_state.state =
({ (reader) with sites = (Rlist.append ((reader : Kava_state.state).sites) (({ index = (reader : Kava_state.state).at; kind = kind } : Kava_state.charged_site))) } : Kava_state.state)

(* port-suspect 4 long-function: 42 lines (Roc line 15) *)
let with_site (reader : Kava_state.state) : Kava_state.state =
begin
let current = (Kava_state.token (reader)) in
let previous = (if (U64.is_eq ((reader : Kava_state.state).at) (0)) then (begin
Lexer.Punct (";")
end)
else (begin
((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind
end)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 22) *)
let after = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
let is_member = (((Lexer.token_kind_is_eq (previous) (Lexer.Punct (".")))) || ((Lexer.token_kind_is_eq (previous) (Lexer.Punct ("?."))))) in
let is_super = (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.minus_saturated ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind) (Lexer.Name ("super"))) in
let kind = (match (current : Kava_tokens.spanned).kind with
| Lexer.Name (word) when ((is_member) && ((((Lexer.token_kind_is_eq (after) (Lexer.Punct ("(")))) && ((not (is_super)))))) -> (Called (word))
| Lexer.Name (word) when (((not (is_member))) && ((((not ((Kava_reader_syntax.is_keyword (word))))) && ((Lexer.token_kind_is_eq (after) (Lexer.Punct ("+="))))))) -> (begin
(if (is_statement_start (previous) ((current : Kava_tokens.spanned).before)) then (begin
Grown (word)
end)
else (begin
Uncharged
end))
end)
| Lexer.Name (word) when (((Lexer.token_kind_is_eq (previous) (Lexer.Punct ("=")))) && ((Lexer.token_kind_is_eq (after) (Lexer.Punct ("+"))))) -> (begin
let target = ((Kava_state.token_at (reader) ((U64.minus_saturated ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind in
let before_target = ((Kava_state.token_at (reader) ((U64.minus_saturated ((reader : Kava_state.state).at) (3)))) : Kava_tokens.spanned).kind in
let is_field = (((Lexer.token_kind_is_eq (before_target) (Lexer.Punct (".")))) || ((Lexer.token_kind_is_eq (before_target) (Lexer.Punct ("?."))))) in
(if (((U64.is_gte ((reader : Kava_state.state).at) (2))) && ((((Lexer.token_kind_is_eq (target) (Lexer.Name (word)))) && ((not (is_field)))))) then (begin
Grown_by (word)
end)
else (begin
Uncharged
end))
end)
| _ -> (Uncharged)) in
(match ((reader : Kava_state.state).code, kind) with
| (Kava_state.Ordinary, Called (word)) -> ((with_charged (reader) (Kava_state.Called (word))))
| (Kava_state.Ordinary, Grown (word)) -> ((with_charged (reader) (Kava_state.Grown (word))))
| (Kava_state.Ordinary, Grown_by (word)) -> ((with_charged (reader) (Kava_state.Grown_by (word))))
| _ -> (reader))
end

let spread_met (reader : Kava_state.state) : Kava_state.state =
begin
let met = (match (reader : Kava_state.state).code with
| Kava_state.Ordinary -> ((with_charged (reader) (Kava_state.Spread)))
| _ -> (reader)) in
(Kava_state.advance (met))
end

let without_pattern_spreads (reader : Kava_state.state) (first : int) : Kava_state.state =
begin
let next = ((Kava_state.token (reader)) : Kava_tokens.spanned).kind in
(if (((Lexer.token_kind_is_eq (next) (Lexer.Punct ("=")))) || ((((Lexer.token_kind_is_eq (next) (Lexer.Name ("of")))) || ((Lexer.token_kind_is_eq (next) (Lexer.Name ("in"))))))) then (begin
let kept = (Rlist.keep_if ((reader : Kava_state.state).sites) ((fun site ->
(((U64.is_lt ((site : Kava_state.charged_site).index) (first))) || ((((site : Kava_state.charged_site).kind) <> (Kava_state.Spread))))))) in
({ (reader) with sites = kept } : Kava_state.state)
end)
else (begin
reader
end))
end

let name_met (reader : Kava_state.state) (word : Rstr.t) : Kava_state.state =
begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 117) *)
let before = ((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 118) *)
let after = (Kava_state.next_token (reader)) in
let is_field = (((U64.is_gt ((reader : Kava_state.state).at) (0))) && ((((Lexer.token_kind_is_eq (before) (Lexer.Punct (".")))) || ((Lexer.token_kind_is_eq (before) (Lexer.Punct ("?."))))))) in
let is_step = (((Lexer.token_kind_is_eq ((after : Kava_tokens.spanned).kind) (Lexer.Punct ("++")))) || ((Lexer.token_kind_is_eq ((after : Kava_tokens.spanned).kind) (Lexer.Punct ("--"))))) in
let is_postfix = (((Equality.break_is_eq ((after : Kava_tokens.spanned).before) (Lexer.Same_line))) && (is_step)) in
let is_compound = (match (after : Kava_tokens.spanned).kind with
| Lexer.Punct (text) -> ((Rlist.contains ~eq:Rstr.is_eq (Kava_reader_syntax.assignments) (text)))
| _ -> (false)) in
let is_prefixed = (((U64.is_gt ((reader : Kava_state.state).at) (0))) && ((((Lexer.token_kind_is_eq (before) (Lexer.Punct ("++")))) || ((Lexer.token_kind_is_eq (before) (Lexer.Punct ("--"))))))) in
let is_assigned = (Lexer.token_kind_is_eq ((after : Kava_tokens.spanned).kind) (Lexer.Punct ("="))) in
let role = (if ((is_field) && (((is_assigned) || (((is_compound) || (is_postfix)))))) then (begin
Kava_state.Field_written
end)
else ((if is_field then (begin
Kava_state.Field
end)
else ((if is_assigned then (begin
Kava_state.Assigned
end)
else ((if ((is_compound) || (((is_postfix) || (is_prefixed)))) then (begin
Kava_state.Updated
end)
else (begin
Kava_state.Read
end)))))))) in
(Kava_state.with_use (reader) (({ index = (reader : Kava_state.state).at; name = word; role = role } : Kava_state.with_use_argument)))
end

let bound_names (reader : Kava_state.state) (
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 153) *)
from : int) : Rstr.t Rlist.t =
(Rlist.map ((Rlist.keep_if ((Rlist.drop_first ((reader : Kava_state.state).uses) (from))) ((fun met ->
(((met : Kava_state.use).role) = (Kava_state.Bound)))))) ((fun met ->
(met : Kava_state.use).name)))

let bound_name (reader : Kava_state.state) : bound_name_result =
(match ((Kava_state.token (reader)) : Kava_tokens.spanned).kind with
| Lexer.Name (word) when (not ((Kava_reader_syntax.is_keyword (word)))) -> (({ reader = (Kava_state.advance ((Kava_state.with_use (reader) (({ index = (reader : Kava_state.state).at; name = word; role = Kava_state.Bound } : Kava_state.with_use_argument))))); name = word } : bound_name_result))
| _ -> (({ reader = reader; name = "" } : bound_name_result)))
