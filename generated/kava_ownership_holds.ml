(* Generated from kava/roc/KavaOwnershipHolds.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type visited_parameters_error = 
(* port-suspect 2 anonymous-union-type: named for the union visited_parameters takes as error (Roc line 61) *)
Not_visiting

type held_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union held_of takes as error (Roc line 119) *)
Not_held

type part_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union part_of takes as error (Roc line 145) *)
Not_part

type part_of_result = 
(* port-suspect 2 anonymous-record-type: named for the record part_of takes as result (Roc line 144) *)
{ reached : Kava_ownership_types.reached; reach : Kava_ownership_types.reach }

type change_met_argument = 
(* port-suspect 2 anonymous-record-type: named for the record change_met takes as argument (Roc line 222) *)
{ object_ : Roc_shaped_ast.expression; change : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 225) *)
at : Lexer.source_position }

type take_met_argument = 
(* port-suspect 2 anonymous-record-type: named for the record take_met takes as argument (Roc line 283) *)
{ callee : Roc_shaped_ast.expression; call_at : Lexer.source_position; flow : Kava_ownership_types.flow }

type visiting_of_result = 
(* port-suspect 2 anonymous-union-type: named for the union visiting_of takes as result (Roc line 304) *)
Visits of Kava_ownership_types.items_callback | No_visit

type visiting_of_argument = 
(* port-suspect 2 anonymous-record-type: named for the record visiting_of takes as argument (Roc line 303) *)
{ callee : Roc_shaped_ast.expression; count : int }

let rec first_place (tree : Roc_shaped_ast.expression) : (Lexer.source_position, Kava_ownership_names.variable_of_error) result =
(match tree with
| Roc_shaped_ast.Name (_, _, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 17) *)
at) -> (Ok (at))
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 18) *)
object_, _, _) -> ((first_place (object_)))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 19) *)
object_, _, _) -> ((first_place (object_)))
| Roc_shaped_ast.Call (callee, _, _) -> ((first_place (callee)))
| Roc_shaped_ast.New (_, _, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 21) *)
at) -> (Ok (at))
| _ -> (Error (Kava_ownership_names.Unplaced)))

let rec reach_start (tree : Roc_shaped_ast.expression) : Lexer.source_position =
(match tree with
| Roc_shaped_ast.Name (_, _, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 30) *)
at) -> (at)
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 31) *)
object_, _, _) -> ((reach_start (object_)))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 32) *)
object_, _, _) -> ((reach_start (object_)))
| Roc_shaped_ast.Call (callee, _, _) -> ((reach_start (callee)))
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 34) *)
object_, _, _) -> ((reach_start (object_)))
| Roc_shaped_ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 35) *)
object_, _, _) -> ((reach_start (object_)))
| Roc_shaped_ast.Optional_call (callee, _, _) -> ((reach_start (callee)))
| Roc_shaped_ast.Chain (chain) -> ((reach_start (chain)))
| _ -> ((Crash.crash "KavaOwnershipHolds.reach_start: a held variable is reached through its name")))

let part_methods : Rstr.t Rlist.t = (Rlist.of_list [ "get"; "find"; "findLast"; "filter"; "values"; "entries"; "flat"; "toSorted"; "toReversed"; "toSpliced"; "with" ])

let visited_parameters (
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 62) *)
method_ : Rstr.t) (count : int) : int Rlist.t option =
(match method_ with
| "forEach" -> (Some ((Rlist.of_list [ 0 ])))
| "map" -> (Some ((Rlist.of_list [ 0 ])))
| "filter" -> (Some ((Rlist.of_list [ 0 ])))
| "some" -> (Some ((Rlist.of_list [ 0 ])))
| "every" -> (Some ((Rlist.of_list [ 0 ])))
| "find" -> (Some ((Rlist.of_list [ 0 ])))
| "findIndex" -> (Some ((Rlist.of_list [ 0 ])))
| "findLast" -> (Some ((Rlist.of_list [ 0 ])))
| "findLastIndex" -> (Some ((Rlist.of_list [ 0 ])))
| "flatMap" -> (Some ((Rlist.of_list [ 0 ])))
| "sort" -> (Some ((Rlist.of_list [ 0; 1 ])))
| "toSorted" -> (Some ((Rlist.of_list [ 0; 1 ])))
| "reduce" when (U64.is_gt (count) (1)) -> (Some ((Rlist.of_list [ 1 ])))
| "reduce" -> (Some ((Rlist.of_list [ 0; 1 ])))
| "reduceRight" when (U64.is_gt (count) (1)) -> (Some ((Rlist.of_list [ 1 ])))
| "reduceRight" -> (Some ((Rlist.of_list [ 0; 1 ])))
| _ -> (None))

let is_value (typing : Kava_ownership_types.typing) : bool =
(match typing with
| Kava_ownership_types.Typed (Kava_types.Number) -> (true)
| Kava_ownership_types.Typed (Kava_types.Whole32) -> (true)
| Kava_ownership_types.Typed (Kava_types.Whole64) -> (true)
| Kava_ownership_types.Typed (Kava_types.Text) -> (true)
| Kava_ownership_types.Typed (Kava_types.Boolean) -> (true)
| Kava_ownership_types.Typed (Kava_types.Big) -> (true)
| _ -> (false))

let reached_shape (typing : Kava_ownership_types.typing) (reach : Kava_ownership_types.reach) : Kava_ownership_types.typing =
(match (typing, reach) with
| (Kava_ownership_types.Typed (Kava_types.Items (item)), Kava_ownership_types.Item) -> (Kava_ownership_types.Typed (item))
| (Kava_ownership_types.Typed (Kava_types.Text), Kava_ownership_types.Item) -> (Kava_ownership_types.Typed (Kava_types.Text))
| (Kava_ownership_types.Typed (Kava_types.Record (fields)), Kava_ownership_types.Field (key)) -> ((match (Rlist.find_first (fields) ((fun (field_name, _) ->
(Rstr.is_eq (field_name) (key))))) with
| Ok ((_, field)) -> (Kava_ownership_types.Typed (field))
| Error (No_match) -> (Kava_ownership_types.Untyped)))
| _ -> (Kava_ownership_types.Untyped))

let are_items_values (typing : Kava_ownership_types.typing) : bool =
(match typing with
| Kava_ownership_types.Typed (Kava_types.Items (item)) -> ((is_value (Kava_ownership_types.Typed (item))))
| Kava_ownership_types.Typed (Kava_types.Record (fields)) -> ((Rlist.all (fields) ((fun (_, field) ->
(is_value (Kava_ownership_types.Typed (field)))))))
| Kava_ownership_types.Typed (_) -> (true)
| Kava_ownership_types.Untyped -> (false))

let rec held_of (tree : Roc_shaped_ast.expression) (flow : Kava_ownership_types.flow) : Kava_ownership_types.reached option =
(match tree with
| Roc_shaped_ast.Name (_, slot, _) -> ((match (Kava_ownership_names.variable_of ((flow : Kava_ownership_types.flow).walk) (slot)) with
| Ok (variable) -> ((match (Kava_ownership_paths.tracked_of ((flow : Kava_ownership_types.flow).path) (variable)) with
| Ok (tracked) when (((tracked : Kava_ownership_types.tracked).mode) <> (Kava_ownership_types.Plain)) -> (Some (({ root = tracked; shape = (tracked : Kava_ownership_types.tracked).shape } : Kava_ownership_types.reached)))
| _ -> (None)))
| Error (Kava_ownership_names.Unplaced) -> (None)))
| _ -> ((match (part_of (tree) (flow)) with
| Some (part) -> (Some ((part).reached))
| None -> (None))))

and part_of (tree : Roc_shaped_ast.expression) (flow : Kava_ownership_types.flow) : part_of_result option =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 147) *)
let exception Early_return of part_of_result option in
try
begin
let (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 148) *)
object_, reach) = (match tree with
| Roc_shaped_ast.Index (inner, _, _) -> ((inner, Kava_ownership_types.Item))
| Roc_shaped_ast.Optional_index (inner, _, _) -> ((inner, Kava_ownership_types.Item))
| Roc_shaped_ast.Member (inner, key, _) when ((not (Rstr.is_eq (key) ("length"))) && (not (Rstr.is_eq (key) ("size")))) -> ((inner, Kava_ownership_types.Field (key)))
| Roc_shaped_ast.Optional_member (inner, key, _) when ((not (Rstr.is_eq (key) ("length"))) && (not (Rstr.is_eq (key) ("size")))) -> ((inner, Kava_ownership_types.Field (key)))
| Roc_shaped_ast.Call (Roc_shaped_ast.Member (inner, 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 157) *)
method_, _), _, _) when (Rlist.contains ~eq:Rstr.is_eq (part_methods) (method_)) -> (begin
(inner, Kava_ownership_types.Got (method_))
end)
| _ -> ((raise (Early_return (None))))) in
let held = (match (held_of (object_) (flow)) with
| Some (found) -> (found)
| None -> ((raise (Early_return (None))))) in
let shape = (reached_shape ((held : Kava_ownership_types.reached).shape) (reach)) in
(if (is_value (shape)) then (begin
None
end)
else (begin
Some (({ reached = ({ root = (held : Kava_ownership_types.reached).root; shape = shape } : Kava_ownership_types.reached); reach = reach } : part_of_result))
end))
end
with Early_return value -> value

let part_kept (root : Kava_ownership_types.tracked) (reach : Kava_ownership_types.reach) : Rstr.t =
begin
let name = (root : Kava_ownership_types.tracked).name in
let is_lent = (((root : Kava_ownership_types.tracked).mode) = (Kava_ownership_types.Lent_parameter)) in
let (what, take) = (match reach with
| Kava_ownership_types.Item -> ((("`" ^ (name) ^ "[...]`"), ("take it out (`" ^ (name) ^ ".take(i)`)")))
| Kava_ownership_types.Field (key) -> ((("`" ^ (name) ^ "." ^ (key) ^ "`"), ("hand `" ^ (name) ^ "` over whole")))
| Kava_ownership_types.Got ("get") -> ((("`" ^ (name) ^ ".get(...)`"), ("take it out (`" ^ (name) ^ ".take(k)`)")))
| Kava_ownership_types.Got (
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 187) *)
method_) -> ((("`" ^ (name) ^ "." ^ (method_) ^ "(...)`"), ("take each item out (`" ^ (name) ^ ".take(...)`)")))) in
let kept = "and this use would keep it" in
(if is_lent then (begin
((what) ^ " is lent by `" ^ (name) ^ "`, which is lent, " ^ (kept) ^ ": use it in place")
end)
else (begin
((what) ^ " is lent by `" ^ (name) ^ "`, " ^ (kept) ^ ": use it in place, or " ^ (take))
end))
end

let changing_methods : Rstr.t Rlist.t = (Rlist.of_list [ "push"; "pop"; "shift"; "unshift"; "splice"; "sort"; "reverse"; "fill"; "copyWithin"; "set"; "delete"; "clear"; "add"; "take" ])

let change_met ~object_:(
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 228) *)
object_) ~change:(change) ~at:(
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 228) *)
at) (flow : Kava_ownership_types.flow) : (unit, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 228) *)
let exception Early_return of (unit, Lexer.fault) result in
try
begin
let place = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 229) *)
(match (first_place (object_)) with Ok value -> value | Error _ -> at) in
let fix = (fun name ->
("lend it for change instead (`inout " ^ (name) ^ "`)")) in
let root = (match (held_of (object_) (flow)) with
| Some (held) -> ((held : Kava_ownership_types.reached).root)
| None -> ((raise (Early_return (Ok (())))))) in
let name = (root : Kava_ownership_types.tracked).name in
(match (root : Kava_ownership_types.tracked).mode with
| Kava_ownership_types.Lent_parameter -> (begin
let lent = ("`" ^ (name) ^ "` is lent, and " ^ (change) ^ " would change it") in
Error ((Kava_ownership_names.fault_at (place) (((lent) ^ ": " ^ ((fix (name)))))))
end)
| Kava_ownership_types.Part (container) -> (begin
let is_container = (fun tracked ->
(((tracked : Kava_ownership_types.tracked).variable) = ((container : Kava_ownership_types.container).variable))) in
let is_lent_container = (Rlist.any ((flow : Kava_ownership_types.flow).path) ((fun tracked ->
(((is_container (tracked))) && ((((tracked : Kava_ownership_types.tracked).mode) = (Kava_ownership_types.Lent_parameter))))))) in
(if is_lent_container then (begin
let held_by = (container : Kava_ownership_types.container).name in
let item = ("`" ^ (name) ^ "` is an item lent by `" ^ (held_by) ^ "`, which is lent") in
let lend = ("lend `" ^ (held_by) ^ "` for change instead (`inout " ^ (held_by) ^ "`)") in
let why = ((item) ^ ", and " ^ (change) ^ " would change it: " ^ (lend)) in
Error ((Kava_ownership_names.fault_at (place) (why)))
end)
else (begin
Ok (())
end))
end)
| _ -> (Ok (())))
end
with Early_return value -> value

let method_change_met (callee : Roc_shaped_ast.expression) (flow : Kava_ownership_types.flow) : (unit, Lexer.fault) result =
(match callee with
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 267) *)
object_, 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 267) *)
method_, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 267) *)
at) when (Rlist.contains ~eq:Rstr.is_eq (changing_methods) (method_)) -> (begin
(change_met ~object_:(object_) ~change:(("`" ^ (method_) ^ "`")) ~at:(at) (flow))
end)
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 271) *)
object_, 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 272) *)
method_, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 273) *)
at) when (Rlist.contains ~eq:Rstr.is_eq (changing_methods) (method_)) -> (begin
(change_met ~object_:(object_) ~change:(("`" ^ (method_) ^ "`")) ~at:(at) (flow))
end)
| _ -> (Ok (())))

let take_met ~callee:(callee) ~call_at:(call_at) ~flow:(flow) : (Kava_ownership_types.flow, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 288) *)
let exception Early_return of (Kava_ownership_types.flow, Lexer.fault) result in
try
begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 289) *)
let at = (match callee with
| Roc_shaped_ast.Member (_, "take", dot) -> (dot)
| Roc_shaped_ast.Optional_member (_, "take", dot) -> (dot)
| _ -> ((raise (Early_return (Ok (flow)))))) in
let gathered = (flow : Kava_ownership_types.flow).gathered in
let takes = (Rlist.append ((gathered : Kava_ownership_types.gathered).takes) ((Kava_ownership_types.place_of (at)))) in
let take_calls = (Rlist.append ((gathered : Kava_ownership_types.gathered).take_calls) ((Kava_ownership_types.place_of (call_at)))) in
Ok (({ (flow) with gathered = ({ (gathered) with takes = takes; take_calls = take_calls } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow))
end
with Early_return value -> value

let visiting_of ~callee:(callee) ~count:(count) (flow : Kava_ownership_types.flow) : visiting_of_result =
(match callee with
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 315) *)
object_, 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 315) *)
method_, _) -> ((match ((held_of (object_) (flow)), (visited_parameters (method_) (count))) with
| (Some (held), Some (numbers)) when (not ((are_items_values ((held : Kava_ownership_types.reached).shape)))) -> ((Visits { numbers = numbers; container = ({ name = ((held : Kava_ownership_types.reached).root : Kava_ownership_types.tracked).name; variable = ((held : Kava_ownership_types.reached).root : Kava_ownership_types.tracked).variable } : Kava_ownership_types.container); shape = (reached_shape ((held : Kava_ownership_types.reached).shape) (Kava_ownership_types.Item)) }))
| _ -> (No_visit)))
| _ -> (No_visit))
