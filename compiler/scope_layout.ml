(* Cut over from the transpiler's output for js/roc/ScopeLayout.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

(* Scope layout, as the parser builds it: the names a block (or a function,
   or a `for`) declares, in order, and the redeclarations JavaScript
   refuses. A function declaration may repeat a name only before a `let` or
   `const` has declared it; a `let` or `const` may never repeat one. *)

open Roc
module String_set = Set.Make (String)

let redeclaration at name = Parser_basics.fault_at at ("SyntaxError: Identifier '" ^ name ^ "' has already been declared")

(* The names [statements] declare, after [leading_names] (a function's
   parameters), or the first redeclaration's fault. The layout so far is
   the names, newest first, the names held and the names declared by `let`
   or `const` (lexical). *)
let scope_names (leading_names : string Rlist.t) (statements : Ast.statement Rlist.t) : (string Rlist.t, Lexer.fault) result =
  let declare_lexical (names, held, lexical) (declarator : Ast.declarator) =
    Rlist.fold_left
      (fun layout name ->
        match layout with
        | Error _ -> layout
        | Ok (names, held, lexical) ->
          if String_set.mem name held then Error (redeclaration declarator.declarator_position name)
          else Ok (name :: names, String_set.add name held, String_set.add name lexical))
      (Ok (names, held, lexical))
      (Ast.pattern_names declarator.declarator_pattern)
  in
  let declare layout (statement : Ast.statement) =
    match (layout, statement) with
    | Error _, _ -> layout
    | Ok (names, held, lexical), Function_declaration (definition, _) ->
      let name = definition.function_name in
      if String_set.mem name lexical then Error (redeclaration definition.function_position name)
      else if String_set.mem name held then layout
      else Ok (name :: names, String_set.add name held, lexical)
    | Ok layout, Declare (_, declarators) ->
      Rlist.fold_left (fun layout declarator -> Result.bind layout (fun layout -> declare_lexical layout declarator)) (Ok layout) declarators
    | Ok _, _ -> layout
  in
  let leading = Rlist.fold_left (fun names name -> name :: names) [] leading_names in
  let held = Rlist.fold_left (fun held name -> String_set.add name held) String_set.empty leading_names in
  Result.map
    (fun (names, _, _) -> Rlist.of_list (List.rev names))
    (Rlist.fold_left declare (Ok (leading, held, String_set.empty)) statements)

(* The first name [names] holds twice, if any. *)
let repeated_name (names : string Rlist.t) =
  let found, _ =
    Rlist.fold_left
      (fun (found, seen) name ->
        match found with
        | Some _ -> (found, seen)
        | None -> if String_set.mem name seen then (Some name, seen) else (None, String_set.add name seen))
      (None, String_set.empty) names
  in
  found

(* A block's scoping: Scoped with its names when it declares any. *)
let scoping_of (statements : Ast.statement Rlist.t) : (Ast.scoping, Lexer.fault) result =
  let declares = Rlist.any statements (fun (listed : Ast.statement) -> match listed with Declare _ | Function_declaration _ -> true | _ -> false) in
  if declares then Result.map (fun names -> Ast.Scoped names) (scope_names Rlist.empty statements) else Ok Ast.Unscoped

(* An anonymous function takes the name it is bound to. *)
let with_name_given (tree : Ast.expression) name : Ast.expression =
  match tree with
  | Function definition when definition.function_name = "" -> Function { definition with function_name = name }
  | _ -> tree

let named_for (tree : Ast.expression) (bound : Ast.pattern) = match bound with Leaf (To_name (name, _, _)) -> with_name_given tree name | _ -> tree

let is_leaf (bound : Ast.pattern) = match bound with Leaf _ -> true | _ -> false
