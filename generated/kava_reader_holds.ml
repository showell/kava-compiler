(* Generated from kava/roc/KavaReaderHolds.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type handed_name_argument = 
(* port-suspect 2 anonymous-record-type: named for the record handed_name takes as argument (Roc line 93) *)
{ is_whole : bool; fix : Rstr.t }

type held_word_result = 
(* port-suspect 2 anonymous-union-type: named for the union held_word takes as result (Roc line 242) *)
Own | Lent | In_out | Unheld

type lent_marked_argument = 
(* port-suspect 2 anonymous-record-type: named for the record lent_marked takes as argument (Roc line 263) *)
{ keyword : Kava_tokens.spanned; first : int; place : Rstr.t; first_start : int; src : int Rlist.t }

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let is_held_opener (reader : Kava_state.state) (word : Rstr.t) : bool =
begin
let next = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
let is_literal = (((Lexer.token_kind_is_eq (next) (Lexer.Punct ("[")))) || ((Lexer.token_kind_is_eq (next) (Lexer.Punct ("{"))))) in
let is_call = (Lexer.token_kind_is_eq (next) (Lexer.Punct ("("))) in
let is_named = (if (U64.is_eq ((reader : Kava_state.state).at) (0)) then (begin
false
end)
else (begin
let previous = ((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind in
(((Lexer.token_kind_is_eq (previous) (Lexer.Punct (".")))) || ((((Lexer.token_kind_is_eq (previous) (Lexer.Punct ("?.")))) || ((Lexer.token_kind_is_eq (previous) (Lexer.Name ("function")))))))
end)) in
let is_word = (Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "own"; "lent"; "inout" ])) (word)) in
((is_word) && (((((is_literal) || (is_call))) && ((not (is_named))))))
end

let held_opener_fault (word : Rstr.t) (opener : Lexer.token_kind) : Rstr.t =
begin
let named = (if (Lexer.token_kind_is_eq (opener) (Lexer.Punct ("["))) then ("`const xs = [...]`")
else ("`const o = {...}`")) in
let no_owner = "a literal has no owner to lend from" in
let does = (match word with
| "own" -> ("hands over a variable: a literal has no owner to hand it over")
| "inout" -> (("lends a variable for change: " ^ (no_owner) ^ "; name it first (" ^ (named) ^ ")"))
| _ -> (("lends a variable: " ^ (no_owner)))) in
let bare = ("name it first (" ^ (named) ^ ") or pass it bare") in
(if (Lexer.token_kind_is_eq (opener) (Lexer.Punct ("("))) then (begin
let placed = ("`" ^ (word) ^ "` goes before a variable's bare name, `" ^ (word) ^ " a`") in
let call = ("JavaScript reads `" ^ (word) ^ "(...)` as a call of a function `" ^ (word) ^ "`") in
((placed) ^ ": " ^ (call) ^ ", which KavaScript doesn't allow: drop the parentheses")
end)
else ((if (Rstr.is_eq (word) ("inout")) then (begin
("`inout` " ^ (does))
end)
else (begin
("`" ^ (word) ^ "` " ^ (does) ^ "; " ^ (bare))
end))))
end

(* port-suspect 4 long-function: 44 lines (Roc line 97) *)
let handed_name (reader : Kava_state.state) ~is_whole:(is_whole) ~fix:(fix) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
let named = (Kava_state.next_token (reader)) in
let name = (or_fault ((match (named : Kava_tokens.spanned).kind with
| Lexer.Name (word) when is_whole -> (Ok (word))
| _ -> (Error ((Kava_state.fault_here (reader) (fix))))))) in
(if (((reader : Kava_state.state).code) <> (Kava_state.Ordinary)) then (begin
(raise (Fault ((Kava_state.fault_here (reader) ("a ghost or a clause can't hand a value over")))))
end)
else (let poisoned = ({ start = (keyword : Kava_tokens.spanned).start; end_ = (named : Kava_tokens.spanned).end_; text = (Kava_checks.handed_over (({ file = (reader : Kava_state.state).file; name = name; line = (keyword : Kava_tokens.spanned).line } : Kava_checks.handed_over_argument))) } : Edits.edit) in
let cut = (Edits.deletion ((reader : Kava_state.state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = (keyword : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 124) *)
let from = (reader : Kava_state.state).at in
let edited = (Kava_state.with_edits (reader) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ poisoned ]) } : Kava_state.with_edits_argument))) in
let handed = (Kava_state.with_use (edited) (({ index = (U64.plus (from) (1)); name = name; role = Kava_state.Handed } : Kava_state.with_use_argument))) in
let held = (Rlist.append ((handed : Kava_state.state).argument_holds) (({ index = (U64.plus (from) (1)); hold = Kava_checks.Owned } : Kava_state.state_argument_holds))) in
({ (handed) with at = (U64.plus (from) (2)); argument_holds = held } : Kava_state.state)))
end

let handover (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
(match (begin

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 68) *)
let after = ((Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind in
let is_whole = (((Lexer.token_kind_is_eq (after) (Lexer.Punct (",")))) || ((Lexer.token_kind_is_eq (after) (Lexer.Punct (")"))))) in
let fix = "`own` hands over a variable: write `own <name>`" in
(handed_name (reader) ~is_whole:(is_whole) ~fix:(fix))
end) with value -> Ok value | exception Fault error -> Error error)

let assigned_handover (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
(match (begin

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 78) *)
let after = (Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) in
let is_end = (match (after : Kava_tokens.spanned).kind with
| Lexer.Punct (";") -> (true)
| Lexer.Punct (",") -> (true)
| Lexer.Punct (")") -> (true)
| Lexer.Punct ("}") -> (true)
| Lexer.End -> (true)
| _ -> ((Equality.break_is_eq ((after : Kava_tokens.spanned).before) (Lexer.New_line)))) in
let fix = "`own` after `=` hands over a variable: write `= own <name>`" in
(handed_name (reader) ~is_whole:(is_end) ~fix:(fix))
end) with value -> Ok value | exception Fault error -> Error error)

(* port-suspect 4 long-function: 43 lines (Roc line 145) *)
let lending_for_change (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
begin
let keyword = (Kava_state.token (reader)) in
let named = (Kava_state.next_token (reader)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 148) *)
let after = ((Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind in
let* tried_1 = (match (named : Kava_tokens.spanned).kind with
| Lexer.Name (word) when (((Lexer.token_kind_is_eq (after) (Lexer.Punct (",")))) || ((Lexer.token_kind_is_eq (after) (Lexer.Punct (")"))))) -> (Ok (word))
| _ -> (Error ((Kava_state.fault_here (reader) ("`inout` lends a variable for change: write `inout <name>`"))))) in
let name = tried_1 in
(if (((reader : Kava_state.state).code) <> (Kava_state.Ordinary)) then (begin
Error ((Kava_state.fault_here (reader) ("a ghost or a clause can't lend a value for change")))
end)
else (let cut = (Edits.deletion ((reader : Kava_state.state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = (keyword : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 171) *)
let from = (reader : Kava_state.state).at in
let edited = (Kava_state.with_edits (reader) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ cut ]) } : Kava_state.with_edits_argument))) in
let used = (Kava_state.with_use (edited) (({ index = (U64.plus (from) (1)); name = name; role = Kava_state.Read } : Kava_state.with_use_argument))) in
let held = (Rlist.append ((used : Kava_state.state).argument_holds) (({ index = (U64.plus (from) (1)); hold = Kava_checks.In_out } : Kava_state.state_argument_holds))) in
Ok (({ (used) with at = (U64.plus (from) (2)); argument_holds = held } : Kava_state.state))))
end

(* port-suspect 4 long-function: 46 lines (Roc line 193) *)
let owned_marked (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
begin
let keyword = (Kava_state.token (reader)) in
let declaring = (Kava_state.next_token (reader)) in
let is_const = (Lexer.token_kind_is_eq ((declaring : Kava_tokens.spanned).kind) (Lexer.Name ("const"))) in
(if (((reader : Kava_state.state).code) <> (Kava_state.Ordinary)) then (begin
Error ((Kava_state.fault_here (reader) ("a ghost or a clause can't declare an owned value")))
end)
else (let is_named = (match ((Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> ((not ((Kava_reader_syntax.is_keyword (word)))))
| _ -> (false)) in
(if (not (is_named)) then (begin
Error ((Kava_state.fault_here (reader) ("`own let` and `own const` declare a name: write `own let <name> = ...`")))
end)
else (let cut = (Edits.deletion ((reader : Kava_state.state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = (keyword : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
let as_let = ({ start = (declaring : Kava_tokens.spanned).start; end_ = (declaring : Kava_tokens.spanned).end_; text = "let" } : Edits.edit) in
let checked = (if is_const then (begin
(Rlist.of_list [ cut; as_let ])
end)
else (begin
(Rlist.of_list [ cut ])
end)) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 232) *)
let from = (reader : Kava_state.state).at in
let edited = (Kava_state.with_edits (reader) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = checked } : Kava_state.with_edits_argument))) in
Ok (({ (edited) with owned_declared = (Rlist.append ((edited : Kava_state.state).owned_declared) (({ index = (U64.plus (from) (2)); fixed = is_const } : Kava_state.state_owned_declared))) } : Kava_state.state))))))
end

let held_word (reader : Kava_state.state) : held_word_result =
begin
let next = (Kava_state.next_token (reader)) in
let is_held = (((Kava_state.is_next_on_line (reader))) && ((Kava_reader_syntax.is_clause_start ((next : Kava_tokens.spanned).kind)))) in
(if (not (is_held)) then (begin
Unheld
end)
else ((if (Kava_state.is_word (reader) ("own")) then (begin
Own
end)
else ((if (Kava_state.is_word (reader) ("lent")) then (begin
Lent
end)
else ((if (Kava_state.is_word (reader) ("inout")) then (begin
In_out
end)
else (begin
Unheld
end))))))))
end

let lent_marked (lent : Kava_state.state) ~keyword:(keyword) ~first:(first) ~place:(place) ~first_start:(first_start) ~src:(src) : Kava_state.state =
begin
let text = (Kava_state.one_line (lent) (({ first = first; past = (lent : Kava_state.state).at } : Kava_state.stretch))) in
let said = (Kava_checks.string_literal (("kava: lent " ^ (text) ^ " failed: it was written (" ^ (place) ^ ")"))) in
let opened = ({ start = (keyword : Kava_tokens.spanned).start; end_ = first_start; text = "$kava_lend(" } : Edits.edit) in
let closed = (Edits.insertion (((Kava_state.previous_token (lent)) : Kava_tokens.spanned).end_) ((", " ^ (said) ^ ")"))) in
let cut = (Edits.deletion (src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = (keyword : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
let marked = (Kava_state.with_edits (lent) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ opened; closed ]) } : Kava_state.with_edits_argument))) in
({ (marked) with argument_holds = (Rlist.append ((marked : Kava_state.state).argument_holds) (({ index = first; hold = Kava_checks.Lent } : Kava_state.state_argument_holds))) } : Kava_state.state)
end
