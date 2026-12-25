module String_set = Set.Make (String)

let redeclaration position name = Parser_basics.fault_at position ("SyntaxError: Identifier '" ^ name ^ "' has already been declared")

type layout = { names : string list; held : String_set.t; lexical_names : String_set.t }

let rec declare_lexical (layout : layout) position (names : string list) : (layout, Lexer.fault) result =
  match names with
  | [] -> Ok layout
  | name :: rest ->
    if String_set.mem name layout.held then Error (redeclaration position name)
    else declare_lexical { names = name :: layout.names; held = String_set.add name layout.held; lexical_names = String_set.add name layout.lexical_names } position rest

let rec declare_declarators (layout : layout) (declarators : Ast.js_declarator list) : (layout, Lexer.fault) result =
  match declarators with
  | [] -> Ok layout
  | (declarator : Ast.js_declarator) :: rest -> (
    match declare_lexical layout declarator.position (Ast.pattern_names declarator.pattern) with
    | Ok layout -> declare_declarators layout rest
    | Error _ as fault -> fault)

let scope_names (leading_names : string list) (statements : Ast.js_statement list) : (string list, Lexer.fault) result =
  let rec declare (layout : layout) (statements : Ast.js_statement list) =
    match statements with
    | [] -> Ok (List.rev layout.names)
    | Function_declaration { definition = { name; _ } as definition; _ } :: rest ->
      if String_set.mem name layout.lexical_names then Error (redeclaration definition.position name)
      else if String_set.mem name layout.held then declare layout rest
      else declare { layout with names = name :: layout.names; held = String_set.add name layout.held } rest
    | ((Declare _ | Declare_owned _) as declaring) :: rest -> (
      match declare_declarators layout (Ast.declarators declaring) with Ok layout -> declare layout rest | Error _ as fault -> fault)
    | _ :: rest -> declare layout rest
  in
  declare { names = List.rev leading_names; held = String_set.of_list leading_names; lexical_names = String_set.empty } statements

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

let statements_scope (statements : Ast.js_statement list) : (string list option, Lexer.fault) result =
  let declares = statements |> List.exists (fun (listed : Ast.js_statement) -> match listed with Declare _ | Declare_owned _ | Function_declaration _ -> true | _ -> false) in
  if declares then Result.map Option.some (scope_names [] statements) else Ok None
