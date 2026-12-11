(* Generated from kava/roc/KavaOwnershipHandlings.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type names_variable_argument = 
(* port-suspect 2 anonymous-record-type: named for the record names_variable takes as argument (Roc line 56) *)
{ code : Roc_shaped_ast.expression; variable : Kava_ownership_types.variable }

type parameter_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union parameter_of takes as error (Roc line 97) *)
Unknown

type parameter_of_result = 
(* port-suspect 2 anonymous-record-type: named for the record parameter_of takes as result (Roc line 92) *)
{ callee : Rstr.t; name : Rstr.t; hold : Kava_checks.parameter_hold }

type parameter_of_argument = 
(* port-suspect 2 anonymous-record-type: named for the record parameter_of takes as argument (Roc line 90) *)
{ callee : Roc_shaped_ast.expression; number : int }

type argument_handling_argument = 
(* port-suspect 2 anonymous-record-type: named for the record argument_handling takes as argument (Roc line 122) *)
{ tree : Roc_shaped_ast.expression; hold : Kava_checks.parameter_hold; parameter : parameter_of_result option }

type is_lent_twice_argument = 
(* port-suspect 2 anonymous-record-type: named for the record is_lent_twice takes as argument (Roc line 173) *)
{ callee : Roc_shaped_ast.expression; arguments : Roc_shaped_ast.element Rlist.t; number : int; variable : Kava_ownership_types.variable }

let self_giving_methods : Rstr.t Rlist.t = (Rlist.of_list [ "slice"; "substring"; "trim"; "trimStart"; "trimEnd"; "concat"; "padStart"; "padEnd"; "replace"; "replaceAll"; "repeat"; "toString"; "valueOf"; "toUpperCase"; "toLowerCase"; "split"; "at" ])

let is_lengthening (tree : Roc_shaped_ast.expression) : bool =
(match tree with
| Roc_shaped_ast.Text (text) -> ((not ((Rstr.is_empty (text)))))
| Roc_shaped_ast.Number (_, _) -> (true)
| _ -> (false))

let is_console_log (callee : Roc_shaped_ast.expression) : bool =
(match callee with
| Roc_shaped_ast.Member (Roc_shaped_ast.Name ("console", Roc_shaped_ast.Global (_), _), "log", _) -> (true)
| _ -> (false))

let rec names_variable ~code:(code) ~variable:(variable) (walk : Kava_ownership_types.walk) : bool =
begin
let inside = (fun inner ->
(names_variable ~code:(inner) ~variable:(variable) (walk))) in
let element_names = (fun items ->
(Rlist.any (items) ((fun item ->
(match item with
| Roc_shaped_ast.Single (inner) -> ((inside (inner)))
| Roc_shaped_ast.Spread (inner, _) -> ((inside (inner)))))))) in
(match code with
| Roc_shaped_ast.Name (_, slot, _) -> ((match (Kava_ownership_names.variable_of (walk) (slot)) with
| Ok (named) -> (((named) = (variable)))
| Error (_) -> (false)))
| Roc_shaped_ast.Template (_, parts, _) -> ((Rlist.any (parts) (inside)))
| Roc_shaped_ast.Array_lit (items, _) -> ((element_names (items)))
| Roc_shaped_ast.Unary (_, operand, _) -> ((inside (operand)))
| Roc_shaped_ast.Binary (_, left, right, _) -> ((((inside (left))) || ((inside (right)))))
| Roc_shaped_ast.Logical (_, left, right) -> ((((inside (left))) || ((inside (right)))))
| Roc_shaped_ast.Conditional (test, yes, no) -> ((((inside (test))) || ((((inside (yes))) || ((inside (no)))))))
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 80) *)
object_, _, _) -> ((inside (object_)))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 81) *)
object_, key, _) -> ((((inside (object_))) || ((inside (key)))))
| Roc_shaped_ast.Call (callee, arguments, _) -> ((((inside (callee))) || ((element_names (arguments)))))
| Roc_shaped_ast.Chain (chain) -> ((inside (chain)))
| _ -> (false))
end

let parameter_of ~callee:(callee) ~number:(number) (flow : Kava_ownership_types.flow) : parameter_of_result option =
(match callee with
| Roc_shaped_ast.Name (_, slot, _) -> ((match (Kava_ownership_names.variable_of ((flow : Kava_ownership_types.flow).walk) (slot)) with
| Ok (variable) -> ((match (Rdict.get (((flow : Kava_ownership_types.flow).gathered : Kava_ownership_types.gathered).callees) (variable)) with
| Ok (found) -> ((match (Rlist.get ((found : Kava_ownership_types.callee).holds) (number)) with
| Ok (held) -> (Some (({ callee = (found : Kava_ownership_types.callee).name; name = (held : Kava_ownership_types.held).name; hold = (held : Kava_ownership_types.held).hold } : parameter_of_result)))
| Error (Out_of_bounds) -> (None)))
| Error (Key_not_found) -> (None)))
| Error (Kava_ownership_names.Unplaced) -> (None)))
| _ -> (None))

let is_name (tree : Roc_shaped_ast.expression) : bool =
(match tree with
| Roc_shaped_ast.Name (_, _, _) -> (true)
| _ -> (false))

let argument_handling ~tree:(tree) ~hold:(hold) ~parameter:(parameter) (is_log : bool) : (Kava_ownership_types.handling, Rstr.t) result =
begin
let written = (match tree with
| Roc_shaped_ast.Name (name, _, _) -> (name)
| _ -> ("the argument")) in
(match (hold, parameter) with
| (Kava_checks.In_out, Some (held)) when (((held : parameter_of_result).hold) <> (Kava_checks.In_out)) -> (begin
Error (("`" ^ ((held : parameter_of_result).callee) ^ "`'s parameter `" ^ ((held).name) ^ "` is not `inout`"))
end)
| (_, Some (held)) when (((((held : parameter_of_result).hold) = (Kava_checks.In_out))) && (((hold) <> (Kava_checks.In_out)))) -> (begin
let lends = ("`" ^ ((held : parameter_of_result).callee) ^ "` lends its parameter `" ^ ((held).name) ^ "` for change") in
(if (is_name (tree)) then (begin
Error (((lends) ^ ": write `inout " ^ (written) ^ "`"))
end)
else (begin
let argument = (Kava_typing_syntax.text_of (tree)) in
let copied = ("copy `" ^ (argument) ^ "` to a local, write `inout` before the local") in
Error (((lends) ^ ", and `inout` lends only a variable: " ^ (copied) ^ ", and store it back"))
end))
end)
| (Kava_checks.Shared, Some (held)) when (((((held : parameter_of_result).hold) = (Kava_checks.Owned))) && ((is_name (tree)))) -> (begin
let takes = ("`" ^ ((held : parameter_of_result).callee) ^ "` takes its parameter `" ^ ((held).name) ^ "`") in
Error (((takes) ^ ": hand `" ^ (written) ^ "` over (`own " ^ (written) ^ "`)"))
end)
| (Kava_checks.Lent, Some (held)) when (((held : parameter_of_result).hold) = (Kava_checks.Owned)) -> (begin
let takes = ("`" ^ ((held : parameter_of_result).callee) ^ "` takes its parameter `" ^ ((held).name) ^ "`, so a loan won't do") in
Error (((takes) ^ ": hand `" ^ (written) ^ "` over (`own " ^ (written) ^ "`)"))
end)
| (Kava_checks.Owned, _) -> (Ok (Kava_ownership_types.Handed))
| (Kava_checks.Lent, _) -> (Ok (Kava_ownership_types.Lent))
| (Kava_checks.In_out, _) -> (Ok (Kava_ownership_types.Lent_for_change))
| (Kava_checks.Shared, Some (held)) when (((held : parameter_of_result).hold) = (Kava_checks.Lent)) -> (Ok (Kava_ownership_types.Lent))
| (Kava_checks.Shared, _) when is_log -> (Ok (Kava_ownership_types.Lent))
| (Kava_checks.Shared, _) -> (Ok (Kava_ownership_types.Kept)))
end

let is_lent_twice (({ callee = callee; arguments = arguments; number = number; variable = variable; _ } : is_lent_twice_argument) : is_lent_twice_argument) (walk : Kava_ownership_types.walk) : bool =
begin
let names = (fun inner ->
(names_variable ~code:(inner) ~variable:(variable) (walk))) in
let others = (Rlist.drop_at (arguments) (number)) in
let is_named_again = (Rlist.any (others) ((fun other ->
(match other with
| Roc_shaped_ast.Single (inner) -> ((names (inner)))
| Roc_shaped_ast.Spread (inner, _) -> ((names (inner))))))) in
((is_named_again) || ((names (callee))))
end
