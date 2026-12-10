(* Cut over from the transpiler's output for js/roc/Resolve.roc at commit
   598d741; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* Resolve: the parsed tree with each name's slot placed. A name is local
   (how many scopes out it was declared, and its index among that scope's
   names), global (one of the library's names) or undeclared. ScopeLayout
   gave every scope its names as the parser read them; this pass only looks
   them up. It is pure and total: it raises nothing. *)

open Roc

module Places = Map.Make (String)

(* A tree with every name's slot placed. resolve.mli makes it private, so
   [program] alone makes one, and the printer takes nothing else. *)
type resolved_program = { tree : Ast.program }

(* The scopes around a node: the frames, innermost first, and outside them
   all the library's names. *)
type scopes = { frames : int Places.t list; globals : int Places.t }

(* A scope's names, each with its index; a name listed twice keeps its
   first index. *)
let frame (names : Rstr.t list) : int Places.t =
  let places, _ =
    List.fold_left
      (fun (places, index) name -> ((if Places.mem name places then places else Places.add name index places), index + 1))
      (Places.empty, 0) names
  in
  places

(* The scopes inside a new scope of these names. *)
let enter (scopes : scopes) (names : Rstr.t list) : scopes = { scopes with frames = frame names :: scopes.frames }

let slot (scopes : scopes) (name : Rstr.t) : Ast.slot =
  let rec find hops frames =
    match frames with
    | places :: outer -> (
      match Places.find_opt name places with Some index -> Ast.Local { hops; index } | None -> find (hops + 1) outer)
    | [] -> ( match Places.find_opt name scopes.globals with Some index -> Ast.Global index | None -> Ast.Undeclared)
  in
  find 0 scopes.frames

let rec block (scopes : scopes) (block : Ast.block) : Ast.block =
  let inner = match block.scoping with Scoped names -> enter scopes names | Unscoped -> scopes in
  { block with statements = List.map (statement inner) block.statements }

(* One case for each statement form: long, as a dispatcher is. *)
and statement (scopes : scopes) (source : Ast.statement) : Ast.statement =
  match source with
  | Expression tree -> Expression (expression scopes tree)
  | Declare (binding, declarations) -> Declare (binding, List.map (declarator scopes) declarations)
  | Function_declaration declared ->
    Function_declaration { declared with definition = function_definition scopes declared.definition; slot = slot scopes declared.name }
  | If (test, yes, no) -> If (expression scopes test, statement scopes yes, statement scopes no)
  | While loop -> While { loop with test = expression scopes loop.test; body = statement scopes loop.body }
  | For loop ->
    let inner = enter scopes loop.names in
    For
      {
        loop with
        init = statement inner loop.init;
        test = (match loop.test with Tested tree -> Ast.Tested (expression inner tree) | Always -> Always);
        update = Option.map (expression inner) loop.update;
        body = statement inner loop.body;
      }
  | For_of loop ->
    let inner = enter scopes loop.names in
    (* The iterable is read outside the loop's scope. *)
    For_of
      {
        loop with
        pattern = pattern inner loop.pattern;
        iterable = expression scopes loop.iterable;
        body = statement inner loop.body;
      }
  | Block_statement inner -> Block_statement (block scopes inner)
  | Return tree -> Return (expression scopes tree)
  | Throw (tree, site) -> Throw (expression scopes tree, site)
  | Switch switch ->
    let inner = match switch.scoping with Scoped names -> enter scopes names | Unscoped -> scopes in
    let case (each : Ast.case) : Ast.case =
      {
        test = (match each.test with Matches tree -> Ast.Matches (expression inner tree) | Otherwise -> Otherwise);
        statements = List.map (statement inner) each.statements;
      }
    in
    (* The discriminant is read outside the cases' scope. *)
    Switch { switch with discriminant = expression scopes switch.discriminant; cases = List.map case switch.cases }
  | Try { block = tried; handler; finalizer } ->
    let handler =
      match handler with
      | Some (clause : Ast.catch_clause) ->
        let inner = match clause.parameter with Some _ -> enter scopes clause.names | None -> scopes in
        Some
          {
            clause with
            parameter = Option.map (pattern inner) clause.parameter;
            body = block inner clause.body;
          }
      | None -> None
    in
    let finalizer = Option.map (block scopes) finalizer in
    Try { block = block scopes tried; handler; finalizer }
  | Labelled (label, body) -> Labelled (label, statement scopes body)
  | (Break _ | Continue _ | Empty) as unchanged -> unchanged

and declarator (scopes : scopes) (given : Ast.declarator) : Ast.declarator =
  {
    given with
    init = Option.map (expression scopes) given.init;
    pattern = pattern scopes given.pattern;
  }

(* One case for each expression form: long, as a dispatcher is. *)
and expression (scopes : scopes) (tree : Ast.expression) : Ast.expression =
  let each = expression scopes in
  match tree with
  | (Number _ | Text _ | Boolean _ | Null | Undefined) as unchanged -> unchanged
  | Template (texts, parts, places) -> Template (texts, List.map each parts, places)
  | Name (name, _, site) -> Name (name, slot scopes name, site)
  | Array_lit (items, position) -> Array_lit (List.map (element scopes) items, position)
  | Object_lit parts ->
    Object_lit
      (parts |> List.map (fun (part : Ast.object_part) : Ast.object_part ->
           match part with
           | Field p -> Field { p with value = each p.value }
           | Object_spread (spread, site) -> Object_spread (each spread, site)))
  | Unary (operator, left, site) -> Unary (operator, each left, site)
  | Binary (operator, left, right, site) -> Binary (operator, each left, each right, site)
  | Logical (operator, left, right) -> Logical (operator, each left, each right)
  | Conditional (test, yes, no) -> Conditional (each test, each yes, each no)
  | Assign (assigned, operator, value, site) -> Assign (target scopes assigned, operator, each value, site)
  | Update (assigned, step, fixity, site) -> Update (target scopes assigned, step, fixity, site)
  | Member (receiver, key, site) -> Member (each receiver, key, site)
  | Index (receiver, key, site) -> Index (each receiver, each key, site)
  | Call (callee, arguments, site) -> Call (each callee, List.map (element scopes) arguments, site)
  | Function definition -> Function (function_definition scopes definition)
  | Optional_member (receiver, key, site) -> Optional_member (each receiver, key, site)
  | Optional_index (receiver, key, site) -> Optional_index (each receiver, each key, site)
  | Optional_call (callee, arguments, site) -> Optional_call (each callee, List.map (element scopes) arguments, site)
  | Chain chain -> Chain (each chain)
  | New (callee, arguments, site) -> New (each callee, List.map (element scopes) arguments, site)
  | Instance (classes, methods) -> Instance (classes, each methods)
  | Instance_of (value, class_expression, name, site) -> Instance_of (each value, each class_expression, name, site)
  | Destructure (assigned, value, site) -> Destructure (pattern scopes assigned, each value, site)

and element (scopes : scopes) (given : Ast.element) : Ast.element =
  match given with Single tree -> Single (expression scopes tree) | Spread (tree, site) -> Spread (expression scopes tree, site)

(* A function's parameters and body are read inside its own scope. *)
and function_definition (scopes : scopes) (definition : Ast.function_definition) : Ast.function_definition =
  let inner = enter scopes definition.locals in
  {
    definition with
    parameters =
      {
        definition.parameters with
        binding =
          (match definition.parameters.binding with
           | Plain -> Plain
           | Patterned { items; rest } -> Ast.Patterned { items = List.map (defaulted_pattern inner) items; rest = Option.map (pattern inner) rest });
      };
    statements = List.map (statement inner) definition.statements;
  }

and pattern (scopes : scopes) (given : Ast.pattern) : Ast.pattern =
  match given with
  | Leaf assigned -> Leaf (target scopes assigned)
  | Array_pattern (items, rest) ->
    let item (each : Ast.array_item) : Ast.array_item =
      match each with Hole -> Hole | Item item -> Item (defaulted_pattern scopes item)
    in
    Array_pattern (List.map item items, Option.map (pattern scopes) rest)
  | Object_pattern (properties, rest) ->
    let property (each : Ast.property_pattern) : Ast.property_pattern =
      { each with value = defaulted_pattern scopes each.value }
    in
    Object_pattern (List.map property properties, Option.map (pattern scopes) rest)

and defaulted_pattern (scopes : scopes) ({ pattern = bound; default } : Ast.defaulted_pattern) : Ast.defaulted_pattern =
  { pattern = pattern scopes bound; default = Option.map (expression scopes) default }

and target (scopes : scopes) (assigned : Ast.target) : Ast.target =
  match assigned with
  | To_name (name, _, site) -> To_name (name, slot scopes name, site)
  | To_member (receiver, key) -> To_member (expression scopes receiver, key)
  | To_index (receiver, key) -> To_index (expression scopes receiver, expression scopes key)

let program (tree : Ast.program) (library : Ast.library) : resolved_program =
  { tree = block { frames = []; globals = frame (Ast.global_names library) } tree }
