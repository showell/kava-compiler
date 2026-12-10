(* Cut over from the transpiler's output for js/roc/ScopeLayout.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* Scope layout, as the parser builds it: the names a block (or a function,
   or a `for`) declares, in order, and the redeclarations JavaScript
   refuses. A function declaration may repeat a name only before a `let` or
   `const` has declared it; a `let` or `const` may never repeat one. *)

module String_set = Set.Make (String)

let redeclaration position name = Parser_basics.fault_at position ("SyntaxError: Identifier '" ^ name ^ "' has already been declared")

(* A scope's layout so far: its names, newest first; every name it holds;
   and the names `let` or `const` declared (lexical). *)
type layout = { names : string list; held : String_set.t; lexical : String_set.t }

(* [layout] with each of [names] declared by `let` or `const` at
   [position], or the first redeclaration's fault; it stops there. *)
let rec declare_lexical (layout : layout) position (names : string list) : (layout, Lexer.fault) result =
  match names with
  | [] -> Ok layout
  | name :: rest ->
    if String_set.mem name layout.held then Error (redeclaration position name)
    else declare_lexical { names = name :: layout.names; held = String_set.add name layout.held; lexical = String_set.add name layout.lexical } position rest

(* [layout] with each of [declarators] declared, stopping at the first fault. *)
let rec declare_declarators (layout : layout) (declarators : Ast.declarator list) : (layout, Lexer.fault) result =
  match declarators with
  | [] -> Ok layout
  | (declarator : Ast.declarator) :: rest -> (
    match declare_lexical layout declarator.position (Ast.pattern_names declarator.pattern) with
    | Ok layout -> declare_declarators layout rest
    | Error _ as fault -> fault)

(* The names [statements] declare, after [leading_names] (a function's
   parameters), or the first redeclaration's fault: the walk stops there. *)
let scope_names (leading_names : string list) (statements : Ast.statement list) : (string list, Lexer.fault) result =
  let rec declare (layout : layout) (statements : Ast.statement list) =
    match statements with
    | [] -> Ok (List.rev layout.names)
    | Function_declaration (definition, _) :: rest ->
      let name = Ast.declared_name definition in
      if String_set.mem name layout.lexical then Error (redeclaration definition.position name)
      else if String_set.mem name layout.held then declare layout rest
      else declare { layout with names = name :: layout.names; held = String_set.add name layout.held } rest
    | Declare (_, declarators) :: rest -> (
      match declare_declarators layout declarators with Ok layout -> declare layout rest | Error _ as fault -> fault)
    | _ :: rest -> declare layout rest
  in
  declare { names = List.rev leading_names; held = String_set.of_list leading_names; lexical = String_set.empty } statements

(* The first name [names] holds twice, if any. *)
let repeated_name (names : string list) =
  let found, _ =
    List.fold_left
      (fun (found, seen) name ->
        match found with
        | Some _ -> (found, seen)
        | None -> if String_set.mem name seen then (Some name, seen) else (None, String_set.add name seen))
      (None, String_set.empty) names
  in
  found

(* A block's scoping: Scoped with its names when it declares any. *)
let scoping (statements : Ast.statement list) : (Ast.scoping, Lexer.fault) result =
  let declares = statements |> List.exists (fun (listed : Ast.statement) -> match listed with Declare _ | Function_declaration _ -> true | _ -> false) in
  if declares then Result.map (fun names -> Ast.Scoped names) (scope_names [] statements) else Ok Ast.Unscoped

