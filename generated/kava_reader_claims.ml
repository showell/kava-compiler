(* Generated from kava/roc/KavaReaderClaims.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type carrying = { first : int; past : int; side : Edits.side }

type class_named_error = 
(* port-suspect 2 anonymous-union-type: named for the union class_named takes as error (Roc line 14) *)
No_class

type class_named_result = 
(* port-suspect 2 anonymous-union-type: named for the union class_named takes as result (Roc line 14) *)
Kava_state.sized_class option

let class_named (word : Rstr.t) : class_named_result option =
(match word with
| "constant" -> (Some (None))
| "logarithmic" -> (Some (Some (Kava_state.Logarithmic)))
| "linear" -> (Some (Some (Kava_state.Linear)))
| "linearithmic" -> (Some (Some (Kava_state.Linearithmic)))
| "quadratic" -> (Some (Some (Kava_state.Quadratic)))
| "cubic" -> (Some (Some (Kava_state.Cubic)))
| _ -> (None))

let is_drafted (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 28) *)
class_ : Kava_state.sized_class) : bool =
(match class_ with
| Kava_state.Logarithmic -> (false)
| Kava_state.Linear -> (false)
| Kava_state.Linearithmic -> (false)
| Kava_state.Quadratic -> (false)
| Kava_state.Cubic -> (true))

let is_cost_start (reader : Kava_state.state) : bool =
begin
let is_named = (match ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> ((not ((Kava_reader_syntax.is_infix_word (word)))))
| _ -> (false)) in
(((Kava_state.is_word (reader) ("cost"))) && ((((Kava_state.is_next_on_line (reader))) && (is_named))))
end

let enforced_spellings : Rstr.t = (Rstr.concat ("`cost constant`, `cost logarithmic(size)`, `cost linear(size)`, ") ("`cost linearithmic(size)` or `cost quadratic(size)`"))

let classes_named (lead : Rstr.t) : Rstr.t =
((lead) ^ ": write " ^ (enforced_spellings))

let carry (reader : Kava_state.state) (carrying : carrying) : (Kava_state.state, Lexer.fault) result =
begin
let first = (carrying).first in
let past = (carrying).past in
let side = (carrying).side in
let start = ((Kava_state.token_at (reader) (first)) : Kava_tokens.spanned).start in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 75) *)
let end_ = ((Kava_state.token_at (reader) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 75) *)
(U64.minus (past) (1)))) : Kava_tokens.spanned).end_ in
let text = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 76) *)
(match (Rstr.from_utf8 ((Rlist.sublist ((reader : Kava_state.state).src) ~start:(start) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 77) *)
(U64.minus (end_) (start)))))) with Ok value -> value | Error _ -> (Crash.crash "KavaReader.carry: tokens hold whole characters")) in
(if (Rstr.contains (text) ("*/")) then (begin
Error ((Kava_state.fault_here (({ (reader) with at = first } : Kava_state.state)) ("a carried addition can't hold `*/`")))
end)
else (let cut = (Edits.deletion ((reader : Kava_state.state).src) (({ start = start; end_ = end_; side = side } : Edits.cut))) in
let kept = ({ (reader) with carried = (Rlist.append ((reader : Kava_state.state).carried) (({ text = text; line = ((Kava_state.token_at (reader) (first)) : Kava_tokens.spanned).line } : Kava_state.state_carried))) } : Kava_state.state) in
Ok ((Kava_state.with_edits (kept) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ (Edits.insertion (start) ("/* ")); (Edits.insertion (end_) (" */")) ]) } : Kava_state.with_edits_argument))))))
end

let ported_spelling (claim : Rstr.t) (size : Rstr.t) : Rstr.t =
begin
let sized = (fun word ->
("`cost " ^ (word) ^ "(" ^ (size) ^ ")`")) in
(if (Rstr.is_eq (claim) ("1")) then (begin
"`cost constant`"
end)
else ((if (Rstr.is_eq (claim) ("n")) then (begin
(sized ("linear"))
end)
else ((if (((Rstr.is_eq (claim) ("n^2"))) || ((((Rstr.is_eq (claim) ("n\194\178"))) || ((Rstr.is_eq (claim) ("n * n")))))) then (begin
(sized ("quadratic"))
end)
else ((if (Rstr.is_eq (claim) ("log n")) then (begin
(sized ("logarithmic"))
end)
else ((if (Rstr.is_eq (claim) ("n log n")) then (begin
(sized ("linearithmic"))
end)
else ((if (((Rstr.is_eq (claim) ("n^3"))) || ((Rstr.is_eq (claim) ("n\194\179")))) then (begin
(sized ("cubic"))
end)
else (begin
enforced_spellings
end))))))))))))
end
