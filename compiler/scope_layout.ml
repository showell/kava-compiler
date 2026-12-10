(* Cut over from the transpiler's output for js/roc/ScopeLayout.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc
open Try_syntax

type repeated_name_error = 
(* port-suspect 2 anonymous-union-type: named for the union repeated_name takes as error (Roc line 65) *)
None_repeated

let redeclaration (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 61) *)
at : Lexer.source_position) (name : Rstr.t) : Lexer.fault =
(Parser_basics.fault_at (at) (("SyntaxError: Identifier '" ^ (name) ^ "' has already been declared")))

(* port-suspect 3 deep-nesting: blocks 6 deep (Roc line 25) *)
let scope_names (leading_names : Rstr.t Rlist.t) (statements : Ast.statement Rlist.t) : (Rstr.t Rlist.t, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 25) *)
let exception Early_return of (Rstr.t Rlist.t, Lexer.fault) result in
try
begin
let names = ref (leading_names) in
let held = ref ((Rset.from_list (leading_names))) in
let lexical = ref ((Rset.empty)) in
Rlist.iter (statements) (fun listed ->
begin
(match listed with
| Ast.Function_declaration (boxed, _) -> (begin
let definition = boxed in
(if (Rset.contains (!lexical) ((definition : Ast.function_definition).function_name)) then (begin
raise (Early_return (Error ((redeclaration ((definition : Ast.function_definition).function_position) ((definition : Ast.function_definition).function_name)))))
end));
(if (not ((Rset.contains (!held) ((definition : Ast.function_definition).function_name)))) then (begin
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 37) *)
(Rlist.append (!names) ((definition : Ast.function_definition).function_name));
held := (Rset.insert (!held) ((definition : Ast.function_definition).function_name));
()
end))
end)
| Ast.Declare (_, declarations) -> (begin
Rlist.iter (declarations) (fun d ->
begin
Rlist.iter ((Ast.pattern_names ((d : Ast.declarator).declarator_pattern))) (fun name ->
begin
(if (Rset.contains (!held) (name)) then (begin
raise (Early_return (Error ((redeclaration ((d : Ast.declarator).declarator_position) (name)))))
end));
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 47) *)
(Rlist.append (!names) (name));
held := (Rset.insert (!held) (name));
lexical := (Rset.insert (!lexical) (name));
()
end);
()
end);
()
end)
| _ -> (()))
end);
Ok (!names)
end
with Early_return value -> value

let repeated_name (names : Rstr.t Rlist.t) : (Rstr.t, repeated_name_error) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 66) *)
let exception Early_return of (Rstr.t, repeated_name_error) result in
try
begin
let seen = ref ((Rset.empty)) in
Rlist.iter (names) (fun name ->
begin
(if (Rset.contains (!seen) (name)) then (begin
raise (Early_return (Ok (name)))
end));
seen := (Rset.insert (!seen) (name));
()
end);
Error (None_repeated)
end
with Early_return value -> value

let scoping_of (statements : Ast.statement Rlist.t) : (Ast.scoping, Lexer.fault) result =
begin
let declares = (Rlist.any (statements) ((fun listed ->
(match listed with
| Ast.Declare (_, _) -> (true)
| Ast.Function_declaration (_, _) -> (true)
| _ -> (false))))) in
(if declares then (begin
let* tried_1 = (scope_names (Rlist.empty) (statements)) in
Ok (Ast.Scoped (tried_1))
end)
else (begin
Ok (Ast.Unscoped)
end))
end

let with_name_given (tree : Ast.expression) (name : Rstr.t) : Ast.expression =
(match tree with
| Ast.Function (boxed) -> (begin
let definition = boxed in
(if (Rstr.is_eq ((definition : Ast.function_definition).function_name) ("")) then (begin
Ast.Function (({ (definition) with function_name = name } : Ast.function_definition))
end)
else (begin
tree
end))
end)
| _ -> (tree))

let named_for (tree : Ast.expression) (bound : Ast.pattern) : Ast.expression =
(match bound with
| Ast.Leaf (Ast.To_name (name, _, _)) -> ((with_name_given (tree) (name)))
| _ -> (tree))

let is_leaf (bound : Ast.pattern) : bool =
(match bound with
| Ast.Leaf (_) -> (true)
| _ -> (false))
