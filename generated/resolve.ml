(* Generated from js/roc/Resolve.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type scopes = int Rdict.t Rlist.t

let frame (names : Rstr.t Rlist.t) : int Rdict.t =
begin
let places = ref ((Rdict.empty)) in
let at = ref (0) in
Rlist.iter (names) (fun name ->
begin
(if (not ((Rdict.contains (!places) (name)))) then (begin
places := (Rdict.insert (!places) (name) (!at));
()
end));
at := (U64.plus (!at) (1));
()
end);
!places
end

let builtin_names (scopes : scopes) : int Rdict.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 68) *)
(match (Rlist.first (scopes)) with Ok value -> value | Error _ -> (Crash.crash "Resolve.builtin_names: Resolve.program puts the builtins' names first"))

let slot (scopes : scopes) (name : Rstr.t) : Ast.slot =
begin
let frame = ref ((Rlist.len (scopes))) in
let hops = ref (0) in
let found = ref (Ast.Undeclared) in
while (U64.is_gt (!frame) (1)) do
begin
let names = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 46) *)
(match (Rlist.get (scopes) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 46) *)
(U64.minus (!frame) (1)))) with Ok value -> value | Error _ -> (Crash.crash "Resolve.slot: inside the scopes")) in
(match (Rdict.get (names) (name)) with
| Ok (index) -> (begin
found := (Ast.Local { hops = !hops; index = index });
frame := 0;
()
end)
| Error (_) -> (begin
frame := 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 53) *)
(U64.minus (!frame) (1));
hops := (U64.plus (!hops) (1));
()
end))
end
done;
(match !found with
| Ast.Undeclared -> ((match (Rdict.get ((builtin_names (scopes))) (name)) with
| Ok (index) -> (Ast.Global (index))
| Error (_) -> (Ast.Undeclared)))
| placed -> (placed))
end

let rec block (scopes : scopes) (tree_block : Ast.block) : Ast.block =
begin
let inner = (match (tree_block : Ast.block).block_scoping with
| Ast.Scoped (names) -> ((Rlist.append (scopes) ((frame (names)))))
| Ast.Unscoped -> (scopes)) in
({ (tree_block) with block_statements = (Rlist.map ((tree_block : Ast.block).block_statements) ((fun source ->
(statement (inner) (source))))) } : Ast.block)
end

(* port-suspect 4 long-function: 97 lines (Roc line 146) *)
and statement (scopes : scopes) (source : Ast.statement) : Ast.statement =
(match source with
| Ast.Expression (tree) -> (Ast.Expression ((expression (scopes) (tree))))
| Ast.Declare (binding, declarations) -> (Ast.Declare (binding, (Rlist.map (declarations) ((fun given ->
(declarator (scopes) (given)))))))
| Ast.Function_declaration (definition, _) -> ((let evaluated_1 = (fun_ (scopes) (definition)) in
let evaluated_2 = (slot (scopes) ((definition : Ast.function_definition).function_name)) in
Ast.Function_declaration (evaluated_1, evaluated_2)))
| Ast.If (test, yes, no) -> ((let evaluated_1 = (expression (scopes) (test)) in
let evaluated_2 = (statement (scopes) (yes)) in
let evaluated_3 = (statement (scopes) (no)) in
Ast.If (evaluated_1, evaluated_2, evaluated_3)))
| Ast.While (loop) -> (Ast.While ((let evaluated_2 = (expression (scopes) ((loop : Ast.while_loop).while_test)) in
let evaluated_3 = (statement (scopes) ((loop : Ast.while_loop).while_body)) in
({ (loop) with while_test = evaluated_2; while_body = evaluated_3 } : Ast.while_loop))))
| Ast.For (loop) -> (begin
let inner = (Rlist.append (scopes) ((frame ((loop : Ast.for_loop).for_names)))) in
Ast.For ((let evaluated_2 = (statement (inner) ((loop : Ast.for_loop).for_init)) in
let evaluated_3 = (match (loop : Ast.for_loop).for_test with
| Ast.Tested (tree) -> (Ast.Tested ((expression (inner) (tree))))
| Ast.Always -> (Ast.Always)) in
let evaluated_4 = (match (loop : Ast.for_loop).for_update with
| Ast.Updated (tree) -> (Ast.Updated ((expression (inner) (tree))))
| Ast.No_update -> (Ast.No_update)) in
let evaluated_5 = (statement (inner) ((loop : Ast.for_loop).for_body)) in
({ (loop) with for_init = evaluated_2; for_test = evaluated_3; for_update = evaluated_4; for_body = evaluated_5 } : Ast.for_loop)))
end)
| Ast.For_of (loop) -> (begin
let inner = (Rlist.append (scopes) ((frame ((loop : Ast.for_of_loop).for_of_names)))) in
Ast.For_of ((let evaluated_2 = (pattern (inner) ((loop : Ast.for_of_loop).for_of_pattern)) in
let evaluated_3 = (expression (scopes) ((loop : Ast.for_of_loop).for_of_iterable)) in
let evaluated_4 = (statement (inner) ((loop : Ast.for_of_loop).for_of_body)) in
({ (loop) with for_of_pattern = evaluated_2; for_of_iterable = evaluated_3; for_of_body = evaluated_4 } : Ast.for_of_loop)))
end)
| Ast.Block_statement (tree_block) -> (Ast.Block_statement ((block (scopes) (tree_block))))
| Ast.Return (tree) -> (Ast.Return ((expression (scopes) (tree))))
| Ast.Throw (tree, site) -> (Ast.Throw ((expression (scopes) (tree)), site))
| Ast.Switch (switch) -> (begin
let inner = (match (switch : Ast.switch_statement).switch_scoping with
| Ast.Scoped (names) -> ((Rlist.append (scopes) ((frame (names)))))
| Ast.Unscoped -> (scopes)) in
Ast.Switch ((let evaluated_2 = (expression (scopes) ((switch : Ast.switch_statement).switch_discriminant)) in
let evaluated_3 = (Rlist.map ((switch : Ast.switch_statement).switch_cases) ((fun each ->
(let evaluated_1 = (match (each : Ast.case).case_test with
| Ast.Matches (tree) -> (Ast.Matches ((expression (inner) (tree))))
| Ast.Otherwise -> (Ast.Otherwise)) in
let evaluated_2 = (Rlist.map ((each : Ast.case).case_statements) ((fun listed ->
(statement (inner) (listed))))) in
({ case_test = evaluated_1; case_statements = evaluated_2 } : Ast.case))))) in
({ (switch) with switch_discriminant = evaluated_2; switch_cases = evaluated_3 } : Ast.switch_statement)))
end)
| Ast.Try { block = tried; handler = handler; finalizer = finalizer; _ } -> ((let evaluated_1 = (block (scopes) (tried)) in
let evaluated_2 = (match handler with
| Ast.Caught (clause) -> (begin
let inner = (match (clause : Ast.catch_clause).catch_parameter with
| Ast.Bound (_) -> ((Rlist.append (scopes) ((frame ((clause : Ast.catch_clause).catch_names)))))
| Ast.Unbound -> (scopes)) in
Ast.Caught ((let evaluated_2 = (match (clause : Ast.catch_clause).catch_parameter with
| Ast.Bound (bound) -> (Ast.Bound ((pattern (inner) (bound))))
| Ast.Unbound -> (Ast.Unbound)) in
let evaluated_3 = (block (inner) ((clause : Ast.catch_clause).catch_body)) in
({ (clause) with catch_parameter = evaluated_2; catch_body = evaluated_3 } : Ast.catch_clause)))
end)
| Ast.Uncaught -> (Ast.Uncaught)) in
let evaluated_3 = (match finalizer with
| Ast.Finally (final_block) -> (Ast.Finally ((block (scopes) (final_block))))
| Ast.No_finally -> (Ast.No_finally)) in
(Ast.Try { block = evaluated_1; handler = evaluated_2; finalizer = evaluated_3 })))
| Ast.Break (label) -> (Ast.Break (label))
| Ast.Continue (label) -> (Ast.Continue (label))
| Ast.Labelled (label, body) -> (Ast.Labelled (label, (statement (scopes) (body))))
| Ast.Empty -> (Ast.Empty))

and declarator (scopes : scopes) (given : Ast.declarator) : Ast.declarator =
(let evaluated_2 = (match (given : Ast.declarator).declarator_init with
| Ast.Initialized (tree) -> (Ast.Initialized ((expression (scopes) (tree))))
| Ast.Uninitialized -> (Ast.Uninitialized)) in
let evaluated_3 = (pattern (scopes) ((given : Ast.declarator).declarator_pattern)) in
({ (given) with declarator_init = evaluated_2; declarator_pattern = evaluated_3 } : Ast.declarator))

(* port-suspect 4 long-function: 91 lines (Roc line 273) *)
and expression (scopes : scopes) (tree : Ast.expression) : Ast.expression =
begin
let each = (fun expressions ->
(Rlist.map (expressions) ((fun x ->
(expression (scopes) (x)))))) in
(match tree with
| Ast.Number (number, spelling) -> (Ast.Number (number, spelling))
| Ast.Text (text) -> (Ast.Text (text))
| Ast.Template (texts, parts, places) -> (Ast.Template (texts, (each (parts)), places))
| Ast.Boolean (truth) -> (Ast.Boolean (truth))
| Ast.Null -> (Ast.Null)
| Ast.Undefined -> (Ast.Undefined)
| Ast.Name (name, _, site) -> (Ast.Name (name, (slot (scopes) (name)), site))
| Ast.Array_lit (items, 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 283) *)
at) -> (Ast.Array_lit ((Rlist.map (items) ((fun item ->
(element (scopes) (item))))), at))
| Ast.Object_lit (parts) -> (Ast.Object_lit ((Rlist.map (parts) ((fun part ->
(match part with
| Ast.Field (p) -> (Ast.Field (({ (p) with property_value = (expression (scopes) ((p : Ast.property).property_value)) } : Ast.property)))
| Ast.Object_spread (spread, site) -> (Ast.Object_spread ((expression (scopes) (spread)), site))))))))
| Ast.Unary (operator, left, site) -> (Ast.Unary (operator, (expression (scopes) (left)), site))
| Ast.Binary (operator, left, right, site) -> ((let evaluated_2 = (expression (scopes) (left)) in
let evaluated_3 = (expression (scopes) (right)) in
Ast.Binary (operator, evaluated_2, evaluated_3, site)))
| Ast.Logical (operator, left, right) -> ((let evaluated_2 = (expression (scopes) (left)) in
let evaluated_3 = (expression (scopes) (right)) in
Ast.Logical (operator, evaluated_2, evaluated_3)))
| Ast.Conditional (test, yes, no) -> ((let evaluated_1 = (expression (scopes) (test)) in
let evaluated_2 = (expression (scopes) (yes)) in
let evaluated_3 = (expression (scopes) (no)) in
Ast.Conditional (evaluated_1, evaluated_2, evaluated_3)))
| Ast.Assign (assigned, operator, value, site) -> ((let evaluated_1 = (target (scopes) (assigned)) in
let evaluated_3 = (expression (scopes) (value)) in
Ast.Assign (evaluated_1, operator, evaluated_3, site)))
| Ast.Update (assigned, step, fixity, site) -> (Ast.Update ((target (scopes) (assigned)), step, fixity, site))
| Ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 321) *)
object_, key, site) -> (Ast.Member ((expression (scopes) (object_)), key, site))
| Ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 322) *)
object_, key, site) -> ((let evaluated_1 = (expression (scopes) (object_)) in
let evaluated_2 = (expression (scopes) (key)) in
Ast.Index (evaluated_1, evaluated_2, site)))
| Ast.Call (callee, arguments, site) -> ((let evaluated_1 = (expression (scopes) (callee)) in
let evaluated_2 = (Rlist.map (arguments) ((fun argument ->
(element (scopes) (argument))))) in
Ast.Call (evaluated_1, evaluated_2, site)))
| Ast.Function (definition) -> (Ast.Function ((fun_ (scopes) (definition))))
| Ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 333) *)
object_, key, site) -> (Ast.Optional_member ((expression (scopes) (object_)), key, site))
| Ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 334) *)
object_, key, site) -> ((let evaluated_1 = (expression (scopes) (object_)) in
let evaluated_2 = (expression (scopes) (key)) in
Ast.Optional_index (evaluated_1, evaluated_2, site)))
| Ast.Optional_call (callee, arguments, site) -> ((let evaluated_1 = (expression (scopes) (callee)) in
let evaluated_2 = (Rlist.map (arguments) ((fun argument ->
(element (scopes) (argument))))) in
Ast.Optional_call (evaluated_1, evaluated_2, site)))
| Ast.Chain (chain) -> (Ast.Chain ((expression (scopes) (chain))))
| Ast.New (callee, arguments, site) -> ((let evaluated_1 = (expression (scopes) (callee)) in
let evaluated_2 = (Rlist.map (arguments) ((fun argument ->
(element (scopes) (argument))))) in
Ast.New (evaluated_1, evaluated_2, site)))
| Ast.Instance (classes, methods) -> (Ast.Instance (classes, (expression (scopes) (methods))))
| Ast.Instance_of (value, 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 351) *)
class_, name, site) -> ((let evaluated_1 = (expression (scopes) (value)) in
let evaluated_2 = (expression (scopes) (class_)) in
Ast.Instance_of (evaluated_1, evaluated_2, name, site)))
| Ast.Destructure (assigned, value, site) -> ((let evaluated_1 = (pattern (scopes) (assigned)) in
let evaluated_2 = (expression (scopes) (value)) in
Ast.Destructure (evaluated_1, evaluated_2, site))))
end

and element (scopes : scopes) (given : Ast.element) : Ast.element =
(match given with
| Ast.Single (tree) -> (Ast.Single ((expression (scopes) (tree))))
| Ast.Spread (tree, site) -> (Ast.Spread ((expression (scopes) (tree)), site)))

(* port-suspect 1 keyword-rename: fun is an OCaml keyword (Roc line 83) *)
and fun_ (scopes : scopes) (definition : Ast.function_definition) : Ast.function_definition =
begin
let inner = (Rlist.append (scopes) ((frame ((definition : Ast.function_definition).function_names)))) in
(let evaluated_2 = (match (definition : Ast.function_definition).function_binding with
| Ast.Plain -> (Ast.Plain)
| Ast.Patterned { items = items; rest = rest; _ } -> ((let evaluated_1 = (Rlist.map (items) ((fun given ->
(let evaluated_1 = (pattern (inner) ((given : Ast.parameter).parameter_pattern)) in
let evaluated_2 = (pattern_default (inner) ((given : Ast.parameter).parameter_default)) in
({ parameter_pattern = evaluated_1; parameter_default = evaluated_2 } : Ast.parameter))))) in
let evaluated_2 = (pattern_rest (inner) (rest)) in
(Ast.Patterned { items = evaluated_1; rest = evaluated_2 })))) in
let evaluated_3 = (Rlist.map ((definition : Ast.function_definition).function_statements) ((fun source ->
(statement (inner) (source))))) in
({ (definition) with function_binding = evaluated_2; function_statements = evaluated_3 } : Ast.function_definition))
end

and pattern (scopes : scopes) (given : Ast.pattern) : Ast.pattern =
(match given with
| Ast.Leaf (assigned) -> (Ast.Leaf ((target (scopes) (assigned))))
| Ast.Array_pattern (items, rest) -> ((let evaluated_1 = (Rlist.map (items) ((fun item ->
(match item with
| Ast.Hole -> (Ast.Hole)
| Ast.Item (inner, default) -> ((let evaluated_1 = (pattern (scopes) (inner)) in
let evaluated_2 = (pattern_default (scopes) (default)) in
Ast.Item (evaluated_1, evaluated_2))))))) in
let evaluated_2 = (pattern_rest (scopes) (rest)) in
Ast.Array_pattern (evaluated_1, evaluated_2)))
| Ast.Object_pattern (properties, rest) -> ((let evaluated_1 = (Rlist.map (properties) ((fun property ->
(let evaluated_2 = (pattern (scopes) ((property : Ast.property_pattern).property_pattern_pattern)) in
let evaluated_3 = (pattern_default (scopes) ((property : Ast.property_pattern).property_pattern_default)) in
({ property_pattern_key = (property : Ast.property_pattern).property_pattern_key; property_pattern_pattern = evaluated_2; property_pattern_default = evaluated_3 } : Ast.property_pattern))))) in
let evaluated_2 = (pattern_rest (scopes) (rest)) in
Ast.Object_pattern (evaluated_1, evaluated_2))))

and pattern_default (scopes : scopes) (given : Ast.default) : Ast.default =
(match given with
| Ast.Defaulted (tree) -> (Ast.Defaulted ((expression (scopes) (tree))))
| Ast.No_default -> (Ast.No_default))

and pattern_rest (scopes : scopes) (given : Ast.rest) : Ast.rest =
(match given with
| Ast.Rest_of (inner) -> (Ast.Rest_of ((pattern (scopes) (inner))))
| Ast.No_rest -> (Ast.No_rest))

and target (scopes : scopes) (assigned : Ast.target) : Ast.target =
(match assigned with
| Ast.To_name (name, _, site) -> (Ast.To_name (name, (slot (scopes) (name)), site))
| Ast.To_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 265) *)
object_, key) -> (Ast.To_member ((expression (scopes) (object_)), key))
| Ast.To_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 266) *)
object_, key) -> ((let evaluated_1 = (expression (scopes) (object_)) in
let evaluated_2 = (expression (scopes) (key)) in
Ast.To_index (evaluated_1, evaluated_2))))

let program (tree : Ast.program) (library : Ast.library) : Ast.program =
(block ((Rlist.of_list [ (frame ((Ast.global_names_of (library)))) ])) (tree))
