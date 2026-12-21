open Ast

let sort_comparator (s : statement) =
  match s with
  | Expression (Call { callee = Member { key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ }) -> Some binding
  | _ -> None

let binding_bound (program : program) =
  let highest = ref 0 in
  let met base count = if Binding.to_int base >= 0 then highest := max !highest (Binding.to_int base + count) in
  let scope_met = function Some ({ names; base } : scope) -> met base (List.length names) | None -> () in
  scope_met program.scope;
  let shape_met : 'name. 'name function_shape -> unit = fun f -> met f.base (List.length f.locals) in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Function f) -> shape_met f
      | Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> met binding 1
      | Tree_nodes.A_statement (Function_declaration { definition; _ }) -> shape_met definition
      | Tree_nodes.A_statement (Block_statement { scope; _ }) | Tree_nodes.A_statement (Switch { scope; _ }) -> scope_met scope
      | Tree_nodes.A_statement (For { names; base; _ }) | Tree_nodes.A_statement (For_of { names; base; _ }) -> met base (List.length names)
      | Tree_nodes.A_statement (Try { handler = Some { bound = Some (_, scope); _ }; _ }) -> scope_met (Some scope)
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> met binding 1
      | _ -> ())
    program.statements;
  !highest

let holds_function statements : bool =
  let found = ref false in
  Tree_nodes.iter
    (function Tree_nodes.An_expression (Function _) | Tree_nodes.A_statement (Function_declaration _) -> found := true | _ -> ())
    statements;
  !found

let lifted (read : Kava_program.read) : Kava_program.read =
  let program = read.compilers_tree in
  let next = ref (binding_bound program) in
  let added = ref [] in
  let rec statement (s : statement) : statement =
    match s with
    | Expression (Call ({ arguments = [ Single (Function f) ]; _ } as call)) when Sort_comparators.written s <> None ->
        let binding = Binding.nth Binding.first !next in
        incr next;
        let statements = Long_lists.map statement f.statements in
        let name = Printf.sprintf "comparator at line %d, column %d" f.position.line f.position.column in
        let definition : declared_function = { f with name; statements; captures = f.captures && holds_function statements } in
        added := Function_declaration { definition; slot = Local { hops = 0; index = 0; binding } } :: !added;
        Expression (Call { call with arguments = [ Single (Name (name, Local { hops = 0; index = 0; binding }, f.position)) ] })
    | Function_declaration d -> Function_declaration { d with definition = shape d.definition }
    | If (test, yes, no) -> If (test, statement yes, statement no)
    | While w -> While { w with body = statement w.body }
    | For f ->
        let init = statement f.init and body = statement f.body in
        For { f with init; body; captures = f.captures && holds_function [ init; body ] }
    | For_of f ->
        let body = statement f.body in
        For_of { f with body; captures = f.captures && holds_function [ body ] }
    | Block_statement b -> Block_statement (block b)
    | Labelled (label, inner) -> Labelled (label, statement inner)
    | Switch sw ->
        let cases = Long_lists.map (fun (c : case) -> { c with statements = Long_lists.map statement c.statements }) sw.cases in
        Switch { sw with cases; captures = sw.captures && holds_function (Long_lists.concat_map (fun (c : case) -> c.statements) cases) }
    | Try t ->
        Try
          { block = block t.block;
            handler = Option.map (fun (h : catch_clause) -> let body = block h.body in { h with body; captures = h.captures && holds_function body.statements }) t.handler;
            finalizer = Option.map block t.finalizer }
    | Expression _ | Effect _ | Declare _ | Return _ | Throw _ | Break _ | Continue _ | Empty -> s
  and block (b : block) : block =
    let statements = Long_lists.map statement b.statements in
    { b with statements; captures = b.captures && holds_function statements }
  and shape (f : declared_function) : declared_function =
    let statements = Long_lists.map statement f.statements in
    { f with statements; captures = f.captures && holds_function statements }
  in
  let statements = Long_lists.map statement program.statements in
  if !added = [] then read
  else
    let statements = Long_lists.append statements (List.rev !added) in
    { read with compilers_tree = { program with statements; captures = program.captures && holds_function statements } }
