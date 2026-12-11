(* Generated from kava/roc/KavaOwnershipScopes.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type scope_entered_result = 
(* port-suspect 2 anonymous-record-type: named for the record scope_entered takes as result (Roc line 19) *)
{ flow : Kava_ownership_types.flow; serial : int }

type hoisted_flow_argument = 
(* port-suspect 2 anonymous-record-type: named for the record hoisted_flow takes as argument (Roc line 35) *)
{ codes : Roc_shaped_ast.statement Rlist.t; flow : Kava_ownership_types.flow }

type owned_declared_argument = 
(* port-suspect 2 anonymous-record-type: named for the record owned_declared takes as argument (Roc line 82) *)
{ name : Rstr.t; slot : Roc_shaped_ast.slot; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 85) *)
at : Lexer.source_position; count : int; init : Roc_shaped_ast.init }

type callee_known_argument = 
(* port-suspect 2 anonymous-record-type: named for the record callee_known takes as argument (Roc line 123) *)
{ name : Rstr.t; slot : Roc_shaped_ast.slot; definition : Roc_shaped_ast.function_definition }

type parameters_tracked_argument = 
(* port-suspect 2 anonymous-record-type: named for the record parameters_tracked takes as argument (Roc line 162) *)
{ definition : Roc_shaped_ast.function_definition; holds : Kava_ownership_types.held Rlist.t; shapes : Kava_ownership_types.parameter_typing Rlist.t; serial : int; lent_items : Kava_ownership_types.items }

type parameter_index_error = 
(* port-suspect 2 anonymous-union-type: named for the union parameter_index takes as error (Roc line 215) *)
No_name

type items_declared_argument = 
(* port-suspect 2 anonymous-record-type: named for the record items_declared takes as argument (Roc line 241) *)
{ code : Roc_shaped_ast.pattern; container : Kava_ownership_types.container; shape : Kava_ownership_types.typing }

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let shared_hold (name : Rstr.t) : Kava_ownership_types.held =
({ name = name; hold = Kava_checks.Shared } : Kava_state.parameter_hold)

let scope_entered (flow : Kava_ownership_types.flow) : scope_entered_result =
begin
let ({ path = path; gathered = gathered; walk = walk; _ } : Kava_ownership_types.flow) = flow in
let serial = (U64.plus ((gathered : Kava_ownership_types.gathered).serial) (1)) in
let inside = ({ path = path; gathered = ({ (gathered) with serial = serial } : Kava_ownership_types.gathered); walk = ({ (walk) with scopes = (Rlist.append ((walk : Kava_ownership_types.walk).scopes) (serial)) } : Kava_ownership_types.walk) } : Kava_ownership_types.flow) in
({ flow = inside; serial = serial } : scope_entered_result)
end

let callee_known (known : callee_known_argument) (flow : Kava_ownership_types.flow) : Kava_ownership_types.flow =
begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 130) *)
let at = ((known : callee_known_argument).definition : Roc_shaped_ast.function_definition).function_position in
let is_here = (fun fact ->
(Kava_ownership_types.is_place (at) (({ line = (fact : Kava_ownership_types.facts_parameters).line; column = (fact : Kava_ownership_types.facts_parameters).column } : Lexer.source_position)))) in
let holds = (match (Rlist.find_first ((((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).facts : Kava_ownership_types.facts).parameters) (is_here)) with
| Ok (fact) -> ((fact : Kava_ownership_types.facts_parameters).holds)
| Error (No_match) -> ((Rlist.map (((known : callee_known_argument).definition : Roc_shaped_ast.function_definition).function_parameters) (shared_hold)))) in
(match (Kava_ownership_names.variable_of ((flow : Kava_ownership_types.flow).walk) ((known : callee_known_argument).slot)) with
| Ok (variable) -> (begin
let callee = ({ variable = variable; name = (known : callee_known_argument).name; holds = holds } : Kava_ownership_types.callee) in
let ({ path = path; gathered = gathered; walk = walk; _ } : Kava_ownership_types.flow) = flow in
let callees = (gathered : Kava_ownership_types.gathered).callees in
let emptied = ({ (gathered) with callees = (Rdict.empty) } : Kava_ownership_types.gathered) in
({ path = path; gathered = ({ (emptied) with callees = (Rdict.insert (callees) (variable) (callee)) } : Kava_ownership_types.gathered); walk = walk } : Kava_ownership_types.flow)
end)
| Error (Kava_ownership_names.Unplaced) -> (flow))
end

let owned_declared (declaring : owned_declared_argument) (flow : Kava_ownership_types.flow) : Kava_ownership_types.flow =
begin
let ({ name = name; slot = slot; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 91) *)
at; count = count; init = init; _ } : owned_declared_argument) = declaring in
let is_here = (fun fact ->
(Kava_ownership_types.is_place (at) (({ line = (fact : Kava_ownership_types.facts_owned).line; column = (fact : Kava_ownership_types.facts_owned).column } : Lexer.source_position)))) in
(match (Rlist.find_first ((((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).facts : Kava_ownership_types.facts).owned) (is_here)) with
| Ok (fact) -> (begin
(if (U64.is_gt (count) (1)) then (begin
(raise (Fault ((Kava_ownership_names.fault_at (at) ("`own let` and `own const` declare one name")))))
end)
else (let mode = (if (fact : Kava_ownership_types.facts_owned).fixed then (begin
Kava_ownership_types.Owned_const
end)
else (begin
Kava_ownership_types.Owned
end)) in
let shape = (match ((fact : Kava_ownership_types.facts_owned).shape, init) with
| (Kava_ownership_types.Typed (declared), _) -> (Kava_ownership_types.Typed (declared))
| (Kava_ownership_types.Untyped, Roc_shaped_ast.Initialized (Roc_shaped_ast.Text (_))) -> (Kava_ownership_types.Typed (Kava_types.Text))
| (Kava_ownership_types.Untyped, Roc_shaped_ast.Initialized (Roc_shaped_ast.Template (_, _, _))) -> (Kava_ownership_types.Typed (Kava_types.Text))
| (Kava_ownership_types.Untyped, Roc_shaped_ast.Initialized (Roc_shaped_ast.Number (_, _))) -> (Kava_ownership_types.Typed (Kava_types.Number))
| (Kava_ownership_types.Untyped, _) -> (Kava_ownership_types.Untyped)) in
(Kava_ownership_names.declared_in (({ name = name; slot = slot; mode = mode; shape = shape } : Kava_ownership_names.declared_in_argument)) (flow))))
end)
| Error (No_match) -> (flow))
end

(* port-suspect 3 deep-nesting: blocks 6 deep (Roc line 39) *)
let hoisted_flow ~codes:(codes) ~flow:(flow) : (Kava_ownership_types.flow, Lexer.fault) result =
(match (begin
let flow' = ref (flow) in
Rlist.iter (codes) (fun each ->
begin
(match each with
| Roc_shaped_ast.Declare (_, declarators) -> (begin
Rlist.iter (declarators) (fun declarator ->
begin
(match (declarator : Roc_shaped_ast.declarator).declarator_pattern with
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_name (name, slot, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 46) *)
at)) -> (begin
flow' := (owned_declared (({ name = name; slot = slot; at = at; count = (Rlist.len (declarators)); init = (declarator : Roc_shaped_ast.declarator).declarator_init } : owned_declared_argument)) (!flow'));
(match (declarator : Roc_shaped_ast.declarator).declarator_init with
| Roc_shaped_ast.Initialized (Roc_shaped_ast.Function (definition)) -> (begin
let known = ({ name = name; slot = slot; definition = definition } : callee_known_argument) in
flow' := (callee_known (known) (!flow'));
()
end)
| _ -> (()))
end)
| _ -> (()))
end);
()
end)
| Roc_shaped_ast.Function_declaration (definition, slot) -> (begin
let known = ({ name = (definition : Roc_shaped_ast.function_definition).function_name; slot = slot; definition = definition } : callee_known_argument) in
flow' := (callee_known (known) (!flow'));
()
end)
| _ -> (()))
end);
!flow'
end) with value -> Ok value | exception Fault error -> Error error)

let parameter_index (definition : Roc_shaped_ast.function_definition) (number : int) : int option =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 216) *)
let exception Early_return of int option in
try
(match (definition : Roc_shaped_ast.function_definition).function_binding with
| Roc_shaped_ast.Plain -> ((if (U64.is_lt (number) ((Rlist.len ((definition : Roc_shaped_ast.function_definition).function_parameters)))) then (begin
Some (number)
end)
else (begin
None
end)))
| Roc_shaped_ast.Patterned { items = items; rest = rest; _ } -> (begin
let leaf = (match (Rlist.get (items) (number)) with
| Ok (item) -> ((item : Roc_shaped_ast.parameter).parameter_pattern)
| Error (Out_of_bounds) -> ((match rest with
| Roc_shaped_ast.Rest_of (inner) when (U64.is_eq (number) ((Rlist.len (items)))) -> (inner)
| _ -> ((raise (Early_return (None))))))) in
(match leaf with
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_name (_, Roc_shaped_ast.Local { hops = hops; index = index; _ }, _)) when (U64.is_eq (hops) (0)) -> (Some (index))
| _ -> (None))
end))
with Early_return value -> value

(* port-suspect 4 long-function: 42 lines (Roc line 170) *)
let parameters_tracked (
(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 170) *)
function_ : parameters_tracked_argument) (path : Kava_ownership_types.path) : Kava_ownership_types.path =
begin
let path' = ref (path) in
let number = ref (0) in
let holds = (if (Rlist.is_empty ((function_).holds)) then (begin
(Rlist.map (((function_ : parameters_tracked_argument).definition : Roc_shaped_ast.function_definition).function_parameters) (shared_hold))
end)
else (begin
(function_).holds
end)) in
Rlist.iter (holds) (fun held ->
begin
let declared = (match (Rlist.find_first ((function_).shapes) ((fun typed ->
(Rstr.is_eq ((typed : Kava_ownership_types.parameter_typing).name) ((held : Kava_ownership_types.held).name))))) with
| Ok (typed) -> ((typed : Kava_ownership_types.parameter_typing).shape)
| Error (No_match) -> (Kava_ownership_types.Untyped)) in
let (mode, shape) = (match ((held : Kava_ownership_types.held).hold, (function_).lent_items) with
| (Kava_checks.Shared, Kava_ownership_types.Items (visited)) when (Rlist.contains ~eq:U64.is_eq ((visited : Kava_ownership_types.items_callback).numbers) (!number)) -> ((Kava_ownership_types.Part ((visited : Kava_ownership_types.items_callback).container), (visited : Kava_ownership_types.items_callback).shape))
| (Kava_checks.Shared, _) -> ((Kava_ownership_types.Plain, declared))
| (Kava_checks.Owned, _) -> ((Kava_ownership_types.Owned, declared))
| (Kava_checks.Lent, _) -> ((Kava_ownership_types.Lent_parameter, declared))
| (Kava_checks.In_out, _) -> ((Kava_ownership_types.In_out, declared))) in
(match (mode, (parameter_index ((function_ : parameters_tracked_argument).definition) (!number))) with
| (Kava_ownership_types.Plain, _) -> (())
| (_, Some (index)) -> (begin
let tracked = ({ variable = ({ scope = (function_ : parameters_tracked_argument).serial; index = index } : Kava_ownership_types.variable); name = (held : Kava_ownership_types.held).name; mode = mode; status = Kava_ownership_types.Live; owner = (function_ : parameters_tracked_argument).serial; shape = shape } : Kava_ownership_types.tracked) in
path' := (Kava_ownership_paths.with_tracked (!path') (tracked));
()
end)
| (_, None) -> (()));
number := ((!number) + (1));
()
end);
!path'
end

(* port-suspect 4 long-function: 52 lines (Roc line 247) *)

(* port-suspect 2 record-as-named-arguments: 5 callers, not all literals; reads every field; suggested: items_declared ~code ~container ~shape flow (Roc line 247) *)
let rec items_declared (({ code = code; container = container; shape = shape; _ } : items_declared_argument) : items_declared_argument) (flow : Kava_ownership_types.flow) : Kava_ownership_types.flow =
(match code with
| Roc_shaped_ast.Leaf (Roc_shaped_ast.To_name (name, slot, _)) -> ((if (Kava_ownership_holds.is_value (shape)) then (begin
flow
end)
else (begin
(Kava_ownership_names.declared_in (({ name = name; slot = slot; mode = Kava_ownership_types.Part (container); shape = shape } : Kava_ownership_names.declared_in_argument)) (flow))
end)))
| Roc_shaped_ast.Leaf (_) -> (flow)
| Roc_shaped_ast.Array_pattern (items, rest) -> (begin
let inner_shape = (Kava_ownership_holds.reached_shape (shape) (Kava_ownership_types.Item)) in
let flow' = ref (flow) in
Rlist.iter (items) (fun item ->
begin
(match item with
| Roc_shaped_ast.Item (inner, _) -> (begin
let taken = ({ code = inner; container = container; shape = inner_shape } : items_declared_argument) in
flow' := (items_declared (taken) (!flow'));
()
end)
| Roc_shaped_ast.Hole -> (()))
end);
(match rest with
| Roc_shaped_ast.Rest_of (inner) -> ((items_declared (({ code = inner; container = container; shape = Kava_ownership_types.Untyped } : items_declared_argument)) (!flow')))
| Roc_shaped_ast.No_rest -> (!flow'))
end)
| Roc_shaped_ast.Object_pattern (properties, rest) -> (begin
let flow' = (flow) in
let flow' = Rlist.fold_left (fun flow' property ->
begin
let field = (Kava_ownership_holds.reached_shape (shape) (Kava_ownership_types.Field ((property : Roc_shaped_ast.property_pattern).property_pattern_key))) in
let taken = ({ code = (property : Roc_shaped_ast.property_pattern).property_pattern_pattern; container = container; shape = field } : items_declared_argument) in
let flow' = (items_declared (taken) (flow')) in
flow'
end) flow' (properties) in
(match rest with
| Roc_shaped_ast.Rest_of (inner) -> ((items_declared (({ code = inner; container = container; shape = Kava_ownership_types.Untyped } : items_declared_argument)) (flow')))
| Roc_shaped_ast.No_rest -> (flow'))
end))
