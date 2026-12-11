(* Generated from kava/roc/KavaTypingSyntax.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

let rec number_text (value : float) : Rstr.t =
begin
let limit = 18446744073709551615.0 in
let is_whole = (((F64.is_eq ((F64.div_trunc_by (value) (1.0))) (value))) && ((((F64.is_gt (value) ((F64.negate (limit))))) && ((F64.is_lt (value) (limit)))))) in
(if (not (is_whole)) then (begin
(F64.to_str (value))
end)
else ((if (F64.is_lt (value) (0.0)) then (begin
("-" ^ ((number_text ((F64.negate (value))))))
end)
else (begin
let why = "KavaTypingSyntax.number_text: a whole number under 2^64 is a U64" in
(U64.to_str (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 68) *)
(match (F64.to_u64_try (value)) with Ok value -> value | Error _ -> (Crash.crash why))))
end))))
end

let operator_spelling (operator : Roc_shaped_ast.binary_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.Add -> ("+")
| Roc_shaped_ast.Subtract -> ("-")
| Roc_shaped_ast.Multiply -> ("*")
| Roc_shaped_ast.Divide -> ("/")
| Roc_shaped_ast.Remainder -> ("%")
| Roc_shaped_ast.Power -> ("**")
| Roc_shaped_ast.Strict_equal -> ("===")
| Roc_shaped_ast.Strict_not_equal -> ("!==")
| Roc_shaped_ast.Less -> ("<")
| Roc_shaped_ast.Less_or_equal -> ("<=")
| Roc_shaped_ast.Greater -> (">")
| Roc_shaped_ast.Greater_or_equal -> (">=")
| Roc_shaped_ast.Bit_and -> ("&")
| Roc_shaped_ast.Bit_or -> ("|")
| Roc_shaped_ast.Bit_exclusive_or -> ("^")
| Roc_shaped_ast.Shift_left -> ("<<")
| Roc_shaped_ast.Shift_right -> (">>")
| Roc_shaped_ast.Shift_right_unsigned -> (">>>"))

(* port-suspect 4 long-function: 75 lines (Roc line 96) *)
let rec text_of (code : Roc_shaped_ast.expression) : Rstr.t =
begin
let inner = (fun part ->
(match part with
| Roc_shaped_ast.Binary (_, _, _, _) -> (("(" ^ ((text_of (part))) ^ ")"))
| Roc_shaped_ast.Logical (_, _, _) -> (("(" ^ ((text_of (part))) ^ ")"))
| Roc_shaped_ast.Conditional (_, _, _) -> (("(" ^ ((text_of (part))) ^ ")"))
| Roc_shaped_ast.Assign (_, _, _, _) -> (("(" ^ ((text_of (part))) ^ ")"))
| _ -> ((text_of (part))))) in
let listed = (fun items ->
(Rstr.join_with ((Rlist.map (items) ((fun item ->
(match item with
| Roc_shaped_ast.Single (value) -> ((text_of (value)))
| Roc_shaped_ast.Spread (value, _) -> (("..." ^ ((text_of (value)))))))))) (", "))) in
(match code with
| Roc_shaped_ast.Number (value, _) -> ((number_text (value)))
| Roc_shaped_ast.Text (text) -> ((Kava_checks.string_literal (text)))
| Roc_shaped_ast.Template (_, _, _) -> ("a template")
| Roc_shaped_ast.Boolean (true) -> ("true")
| Roc_shaped_ast.Boolean (false) -> ("false")
| Roc_shaped_ast.Null -> ("null")
| Roc_shaped_ast.Undefined -> ("undefined")
| Roc_shaped_ast.Name (name, _, _) -> (name)
| Roc_shaped_ast.Array_lit (_, _) -> ("[...]")
| Roc_shaped_ast.Object_lit (_) -> ("{ ... }")
| Roc_shaped_ast.Unary (Roc_shaped_ast.Not, value, _) -> (("!" ^ ((inner (value)))))
| Roc_shaped_ast.Unary (Roc_shaped_ast.Negate, value, _) -> (("-" ^ ((inner (value)))))
| Roc_shaped_ast.Unary (Roc_shaped_ast.Plus, value, _) -> (("+" ^ ((inner (value)))))
| Roc_shaped_ast.Unary (Roc_shaped_ast.Type_of, value, _) -> (("typeof " ^ ((inner (value)))))
| Roc_shaped_ast.Unary (Roc_shaped_ast.Bit_not, value, _) -> (("~" ^ ((inner (value)))))
| Roc_shaped_ast.Binary (operator, left, right, _) -> ((let evaluated_1 = ((inner (left))) in
let evaluated_3 = ((inner (right))) in
(evaluated_1 ^ " " ^ ((operator_spelling (operator))) ^ " " ^ evaluated_3)))
| Roc_shaped_ast.Logical (Roc_shaped_ast.And, left, right) -> ((let evaluated_1 = ((inner (left))) in
let evaluated_2 = ((inner (right))) in
(evaluated_1 ^ " && " ^ evaluated_2)))
| Roc_shaped_ast.Logical (Roc_shaped_ast.Or, left, right) -> ((let evaluated_1 = ((inner (left))) in
let evaluated_2 = ((inner (right))) in
(evaluated_1 ^ " || " ^ evaluated_2)))
| Roc_shaped_ast.Logical (Roc_shaped_ast.Nullish, left, right) -> ((let evaluated_1 = ((inner (left))) in
let evaluated_2 = ((inner (right))) in
(evaluated_1 ^ " ?? " ^ evaluated_2)))
| Roc_shaped_ast.Conditional (test, yes, no) -> ((let evaluated_1 = ((inner (test))) in
let evaluated_2 = ((inner (yes))) in
let evaluated_3 = ((inner (no))) in
(evaluated_1 ^ " ? " ^ evaluated_2 ^ " : " ^ evaluated_3)))
| Roc_shaped_ast.Assign (target, Roc_shaped_ast.Set, value, _) -> ((let evaluated_1 = ((target_text (target))) in
let evaluated_2 = ((inner (value))) in
(evaluated_1 ^ " = " ^ evaluated_2)))
| Roc_shaped_ast.Assign (target, Roc_shaped_ast.Combine (operator), value, _) -> (begin
let spelled = (operator_spelling (operator)) in
(let evaluated_1 = ((target_text (target))) in
let evaluated_3 = ((inner (value))) in
(evaluated_1 ^ " " ^ (spelled) ^ "= " ^ evaluated_3))
end)
| Roc_shaped_ast.Assign (target, _, value, _) -> ((let evaluated_1 = ((target_text (target))) in
let evaluated_2 = ((inner (value))) in
(evaluated_1 ^ " ??= " ^ evaluated_2)))
| Roc_shaped_ast.Update (target, Roc_shaped_ast.Increment, Roc_shaped_ast.Prefix, _) -> (("++" ^ ((target_text (target)))))
| Roc_shaped_ast.Update (target, Roc_shaped_ast.Decrement, Roc_shaped_ast.Prefix, _) -> (("--" ^ ((target_text (target)))))
| Roc_shaped_ast.Update (target, Roc_shaped_ast.Increment, Roc_shaped_ast.Postfix, _) -> ((((target_text (target))) ^ "++"))
| Roc_shaped_ast.Update (target, Roc_shaped_ast.Decrement, Roc_shaped_ast.Postfix, _) -> ((((target_text (target))) ^ "--"))
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 159) *)
object_, key, _) -> ((((inner (object_))) ^ "." ^ (key)))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 160) *)
object_, key, _) -> ((let evaluated_1 = ((inner (object_))) in
let evaluated_2 = ((text_of (key))) in
(evaluated_1 ^ "[" ^ evaluated_2 ^ "]")))
| Roc_shaped_ast.Call (callee, arguments, _) -> ((let evaluated_1 = ((inner (callee))) in
let evaluated_2 = ((listed (arguments))) in
(evaluated_1 ^ "(" ^ evaluated_2 ^ ")")))
| Roc_shaped_ast.New (callee, arguments, _) -> ((let evaluated_1 = ((inner (callee))) in
let evaluated_2 = ((listed (arguments))) in
("new " ^ evaluated_1 ^ "(" ^ evaluated_2 ^ ")")))
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 163) *)
object_, key, _) -> ((((inner (object_))) ^ "?." ^ (key)))
| Roc_shaped_ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 164) *)
object_, key, _) -> ((let evaluated_1 = ((inner (object_))) in
let evaluated_2 = ((text_of (key))) in
(evaluated_1 ^ "?.[" ^ evaluated_2 ^ "]")))
| Roc_shaped_ast.Optional_call (callee, arguments, _) -> ((let evaluated_1 = ((inner (callee))) in
let evaluated_2 = ((listed (arguments))) in
(evaluated_1 ^ "?.(" ^ evaluated_2 ^ ")")))
| Roc_shaped_ast.Chain (chain) -> ((text_of (chain)))
| Roc_shaped_ast.Function (_) -> ("a function")
| _ -> ("an expression"))
end

and target_text (target : Roc_shaped_ast.target) : Rstr.t =
(match target with
| Roc_shaped_ast.To_name (name, _, _) -> (name)
| Roc_shaped_ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 175) *)
object_, key) -> ((((text_of (object_))) ^ "." ^ (key)))
| Roc_shaped_ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 177) *)
object_, key) -> ((let evaluated_1 = ((text_of (object_))) in
let evaluated_2 = ((text_of (key))) in
(evaluated_1 ^ "[" ^ evaluated_2 ^ "]"))))
