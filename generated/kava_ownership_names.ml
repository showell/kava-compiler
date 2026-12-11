(* Generated from kava/roc/KavaOwnershipNames.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type variable_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union variable_of takes as error (Roc line 20) *)
Unplaced

type name_used_argument = 
(* port-suspect 2 anonymous-record-type: named for the record name_used takes as argument (Roc line 57) *)
{ name : Rstr.t; slot : Roc_shaped_ast.slot; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 60) *)
at : Lexer.source_position; handling : Kava_ownership_types.handling }

type name_assigned_argument = 
(* port-suspect 2 anonymous-record-type: named for the record name_assigned takes as argument (Roc line 174) *)
{ name : Rstr.t; slot : Roc_shaped_ast.slot; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 177) *)
at : Lexer.source_position }

type declared_in_argument = 
(* port-suspect 2 anonymous-record-type: named for the record declared_in takes as argument (Roc line 211) *)
{ name : Rstr.t; slot : Roc_shaped_ast.slot; mode : Kava_ownership_types.mode; shape : Kava_ownership_types.typing }

type owned_variable_error = 
(* port-suspect 2 anonymous-union-type: named for the union owned_variable takes as error (Roc line 241) *)
Not_owned

let fault_at (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 14) *)
at : Lexer.source_position) (why : Rstr.t) : Lexer.fault =
({ why = why; position = at } : Lexer.fault)

let variable_of (walk : Kava_ownership_types.walk) (slot : Roc_shaped_ast.slot) : (Kava_ownership_types.variable, variable_of_error) result =
(match slot with
| Roc_shaped_ast.Local { hops = hops; index = index; _ } -> (begin
let count = (Rlist.len ((walk : Kava_ownership_types.walk).scopes)) in
(if (U64.is_lt (hops) (count)) then (begin
let why = "KavaOwnershipNames.variable_of: a local's scope is among the walk's" in
let serial = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 26) *)
(match (Rlist.get ((walk : Kava_ownership_types.walk).scopes) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 26) *)
(U64.minus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 26) *)
(U64.minus (count) (1))) (hops)))) with Ok value -> value | Error _ -> (Crash.crash why)) in
Ok (({ scope = serial; index = index } : Kava_ownership_types.variable))
end)
else (begin
Error (Unplaced)
end))
end)
| _ -> (Error (Unplaced)))

let argument_hold (walk : Kava_ownership_types.walk) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 37) *)
at : Lexer.source_position) : Kava_checks.parameter_hold =
begin
let is_here = (fun fact ->
(Kava_ownership_types.is_place (at) (({ line = (fact : Kava_ownership_types.facts_arguments).line; column = (fact : Kava_ownership_types.facts_arguments).column } : Lexer.source_position)))) in
(match (Rlist.find_first (((walk : Kava_ownership_types.walk).facts : Kava_ownership_types.facts).arguments) (is_here)) with
| Ok (fact) -> ((fact : Kava_ownership_types.facts_arguments).hold)
| Error (No_match) -> (Kava_checks.Shared))
end

let spent_why (name : Rstr.t) (status : Kava_ownership_types.status) : (unit, Rstr.t) result =
(match status with
| Kava_ownership_types.Live -> (Ok (()))
| Kava_ownership_types.Spent (line) -> (Error (("`" ^ (name) ^ "` is spent: it was handed over at line " ^ ((U64.to_str (line))))))
| Kava_ownership_types.Maybe_spent (line) -> (begin
let handed = ("it was handed over at line " ^ ((U64.to_str (line)))) in
Error (("`" ^ (name) ^ "` may be spent here: " ^ (handed) ^ " on a way that reaches here"))
end))

let item_kept (name : Rstr.t) (container : Rstr.t) : Rstr.t =
begin
let kept = ("`" ^ (name) ^ "` is an item lent by `" ^ (container) ^ "`, and this use would keep it") in
((kept) ^ ": use it in place, or take it out of `" ^ (container) ^ "` (`" ^ (container) ^ ".take(...)`)")
end

(* port-suspect 4 long-function: 99 lines (Roc line 64) *)
let name_used (used : name_used_argument) (flow : Kava_ownership_types.flow) : (Kava_ownership_types.flow, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 64) *)
let exception Early_return of (Kava_ownership_types.flow, Lexer.fault) result in
try
begin
let ({ name = name; slot = slot; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 65) *)
at; handling = handling; _ } : name_used_argument) = used in
let walk = (flow : Kava_ownership_types.flow).walk in
let named = ("`" ^ (name) ^ "`") in
let refused = (fun why ->
Error ((fault_at (at) (why)))) in
let variable = (match (variable_of (walk) (slot)) with
| Ok (found) -> (found)
| Error (Unplaced) -> ((raise (Early_return (Ok (flow)))))) in
(match (Kava_ownership_paths.tracked_of ((flow : Kava_ownership_types.flow).path) (variable)) with
| Error (Kava_ownership_paths.Not_found) -> ((if ((handling) = (Kava_ownership_types.Handed)) then (begin
let tracked = ({ variable = variable; name = name; mode = Kava_ownership_types.Plain; status = Kava_ownership_types.Live; owner = (walk : Kava_ownership_types.walk).function_; shape = Kava_ownership_types.Untyped } : Kava_ownership_types.tracked) in
Ok ((Kava_ownership_paths.spend (flow) ~tracked:(tracked) ~line:((at : Lexer.source_position).line)))
end)
else (begin
Ok (flow)
end)))
| Ok (tracked) -> (begin
let is_outer = not (U64.is_eq ((tracked : Kava_ownership_types.tracked).owner) ((walk : Kava_ownership_types.walk).function_)) in
(if (not (is_outer)) then (begin
(match (spent_why (name) ((tracked : Kava_ownership_types.tracked).status)) with
| Ok (()) -> (())
| Error (why) -> (begin
raise (Early_return ((refused (why))))
end))
end));
let hand_or_lend = ("hand it over (`own " ^ (name) ^ "`) or lend it (`lent " ^ (name) ^ "`)") in
let shares = ((named) ^ " is owned, and this use would share it: " ^ (hand_or_lend)) in
let lent_change = ((named) ^ " is lent for change (`inout`)") in
let no_loan = "a closure can't take a loan" in
let belongs = ((named) ^ " belongs to the closure that took it, which may run again") in
let closure_hands = ((belongs) ^ ": it can't be handed over there") in
(match ((tracked : Kava_ownership_types.tracked).mode, handling) with
| (Kava_ownership_types.Plain, Kava_ownership_types.Handed) when (not (is_outer)) -> (Ok ((Kava_ownership_paths.spend (flow) ~tracked:(tracked) ~line:((at : Lexer.source_position).line))))
| (Kava_ownership_types.Plain, _) -> (Ok (flow))
| (Kava_ownership_types.In_out, _) when is_outer -> ((refused (((lent_change) ^ ", and " ^ (no_loan)))))
| (Kava_ownership_types.Lent_parameter, _) when is_outer -> ((refused (((named) ^ " is lent, and " ^ (no_loan)))))
| (Kava_ownership_types.In_out, Kava_ownership_types.Moved) -> ((refused (((lent_change) ^ ": it can't be handed over"))))
| (Kava_ownership_types.In_out, Kava_ownership_types.Handed) -> ((refused (((lent_change) ^ ": it can't be handed over"))))
| (Kava_ownership_types.In_out, Kava_ownership_types.Kept) -> ((refused (((lent_change) ^ ", and this use would share it"))))
| (Kava_ownership_types.In_out, _) -> (Ok (flow))
| (Kava_ownership_types.Lent_parameter, Kava_ownership_types.Moved) -> ((refused (((named) ^ " is lent: it can't be handed over"))))
| (Kava_ownership_types.Lent_parameter, Kava_ownership_types.Handed) -> ((refused (((named) ^ " is lent: it can't be handed over"))))
| (Kava_ownership_types.Lent_parameter, Kava_ownership_types.Lent_for_change) -> ((refused (((named) ^ " is lent: it can't be lent for change"))))
| (Kava_ownership_types.Lent_parameter, Kava_ownership_types.Kept) -> ((refused (((named) ^ " is lent, and this use would keep it"))))
| (Kava_ownership_types.Lent_parameter, _) -> (Ok (flow))
| (Kava_ownership_types.Part (container), _) when is_outer -> (begin
(refused (((named) ^ " is an item lent by `" ^ ((container : Kava_ownership_types.container).name) ^ "`, and " ^ (no_loan))))
end)
| (Kava_ownership_types.Part (container), Kava_ownership_types.Kept) -> ((refused ((item_kept (name) ((container : Kava_ownership_types.container).name)))))
| (Kava_ownership_types.Part (container), Kava_ownership_types.Moved) -> ((refused ((item_kept (name) ((container : Kava_ownership_types.container).name)))))
| (Kava_ownership_types.Part (container), Kava_ownership_types.Handed) -> ((refused ((item_kept (name) ((container : Kava_ownership_types.container).name)))))
| (Kava_ownership_types.Part (_), _) -> (Ok (flow))
| (_, Kava_ownership_types.Kept) -> ((refused (shares)))
| (_, Kava_ownership_types.Moved) when is_outer -> ((refused (closure_hands)))
| (_, Kava_ownership_types.Handed) when is_outer -> ((refused (closure_hands)))
| (_, _) when is_outer -> (begin
let gathered = (flow : Kava_ownership_types.flow).gathered in
let captured = (if (Rlist.contains ~eq:( = ) ((gathered : Kava_ownership_types.gathered).captured) (variable)) then (begin
(gathered : Kava_ownership_types.gathered).captured
end)
else (begin
(Rlist.append ((gathered : Kava_ownership_types.gathered).captured) (variable))
end)) in
Ok (({ (flow) with gathered = ({ (gathered) with captured = captured } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow))
end)
| (_, Kava_ownership_types.Moved) -> (begin
let spent = (Kava_ownership_paths.spend (flow) ~tracked:(tracked) ~line:((at : Lexer.source_position).line)) in
let gathered = (spent : Kava_ownership_types.flow).gathered in
let moves = (Rlist.append ((gathered : Kava_ownership_types.gathered).moves) ((Kava_ownership_types.place_of (at)))) in
Ok (({ (spent) with gathered = ({ (gathered) with moves = moves } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow))
end)
| (_, Kava_ownership_types.Handed) -> (Ok ((Kava_ownership_paths.spend (flow) ~tracked:(tracked) ~line:((at : Lexer.source_position).line))))
| (_, _) -> (Ok (flow)))
end))
end
with Early_return value -> value

let name_assigned (assigned : name_assigned_argument) (flow : Kava_ownership_types.flow) : (Kava_ownership_types.flow, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 180) *)
let exception Early_return of (Kava_ownership_types.flow, Lexer.fault) result in
try
begin
let variable = (match (variable_of ((flow : Kava_ownership_types.flow).walk) ((assigned : name_assigned_argument).slot)) with
| Ok (found) -> (found)
| Error (Unplaced) -> ((raise (Early_return (Ok (flow)))))) in
let named = ("`" ^ ((assigned : name_assigned_argument).name) ^ "`") in
(match (Kava_ownership_paths.tracked_of ((flow : Kava_ownership_types.flow).path) (variable)) with
| Ok (tracked) -> ((match (tracked : Kava_ownership_types.tracked).mode with
| Kava_ownership_types.Owned_const -> (begin
let why = ((named) ^ " is an owned `const`: it can't be given a new value") in
Error ((fault_at ((assigned : name_assigned_argument).at) (why)))
end)
| Kava_ownership_types.In_out -> (begin
let lost = "a new value wouldn't reach the caller, so change it in place" in
let why = ((named) ^ " is lent for change (`inout`): " ^ (lost)) in
Error ((fault_at ((assigned : name_assigned_argument).at) (why)))
end)
| _ -> (Ok ((Kava_ownership_paths.with_path (flow) ((Kava_ownership_paths.renew ((flow : Kava_ownership_types.flow).path) (variable))))))))
| Error (Kava_ownership_paths.Not_found) -> (Ok (flow)))
end
with Early_return value -> value

let declared_in (declaring : declared_in_argument) (flow : Kava_ownership_types.flow) : Kava_ownership_types.flow =
(match (variable_of ((flow : Kava_ownership_types.flow).walk) ((declaring : declared_in_argument).slot)) with
| Ok (variable) -> (begin
let tracked = ({ variable = variable; name = (declaring : declared_in_argument).name; mode = (declaring).mode; status = Kava_ownership_types.Live; owner = ((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).function_; shape = (declaring).shape } : Kava_ownership_types.tracked) in
(Kava_ownership_paths.with_path (flow) ((Kava_ownership_paths.with_tracked ((flow : Kava_ownership_types.flow).path) (tracked))))
end)
| Error (Unplaced) -> (flow))

let owned_variable (slot : Roc_shaped_ast.slot) (flow : Kava_ownership_types.flow) : Kava_ownership_types.variable option =
(match (variable_of ((flow : Kava_ownership_types.flow).walk) (slot)) with
| Ok (variable) -> ((match (Kava_ownership_paths.tracked_of ((flow : Kava_ownership_types.flow).path) (variable)) with
| Ok (tracked) -> (begin
let is_owned = (((((tracked : Kava_ownership_types.tracked).mode) = (Kava_ownership_types.Owned))) || ((((tracked : Kava_ownership_types.tracked).mode) = (Kava_ownership_types.Owned_const)))) in
(if ((is_owned) && ((U64.is_eq ((tracked : Kava_ownership_types.tracked).owner) (((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).function_)))) then (begin
Some (variable)
end)
else (begin
None
end))
end)
| Error (Kava_ownership_paths.Not_found) -> (None)))
| Error (Unplaced) -> (None))

let with_append (flow : Kava_ownership_types.flow) (made : Kava_ownership_types.append) : Kava_ownership_types.flow =
begin
let gathered = (flow : Kava_ownership_types.flow).gathered in
(if (Rlist.contains ~eq:Kava_ownership_types.append_is_eq ((gathered : Kava_ownership_types.gathered).appends) (made)) then (begin
flow
end)
else (begin
({ (flow) with gathered = ({ (gathered) with appends = (Rlist.append ((gathered : Kava_ownership_types.gathered).appends) (made)) } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow)
end))
end
