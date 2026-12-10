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

(* The scopes around a node: the frames, innermost first, and outside them
   all the library's names. *)
type scopes = { frames : int Places.t list; builtin_names : int Places.t }

(* A scope's names, each with its index; a name listed twice keeps its
   first index. *)
let frame (names : Rstr.t Rlist.t) : int Places.t =
  let places, _ =
    Rlist.fold_left
      (fun (places, index) name -> ((if Places.mem name places then places else Places.add name index places), index + 1))
      (Places.empty, 0) names
  in
  places

(* The scopes inside a new scope of these names. *)
let enter (scopes : scopes) (names : Rstr.t Rlist.t) : scopes = { scopes with frames = frame names :: scopes.frames }

let slot (scopes : scopes) (name : Rstr.t) : Ast.slot =
  let rec find hops frames =
    match frames with
    | places :: outer -> (
      match Places.find_opt name places with Some index -> Ast.Local { hops; index } | None -> find (hops + 1) outer)
    | [] -> ( match Places.find_opt name scopes.builtin_names with Some index -> Ast.Global index | None -> Ast.Undeclared)
  in
  find 0 scopes.frames

let rec block (scopes : scopes) (tree_block : Ast.block) : Ast.block =
  let inner = match tree_block.block_scoping with Scoped names -> enter scopes names | Unscoped -> scopes in
  { tree_block with block_statements = Rlist.map tree_block.block_statements (statement inner) }

(* One case for each statement form: long, as a dispatcher is. *)
and statement (scopes : scopes) (source : Ast.statement) : Ast.statement =
  match source with
  | Expression tree -> Expression (expression scopes tree)
  | Declare (binding, declarations) -> Declare (binding, Rlist.map declarations (declarator scopes))
  | Function_declaration (definition, _) -> Function_declaration (fun_ scopes definition, slot scopes definition.function_name)
  | If (test, yes, no) -> If (expression scopes test, statement scopes yes, statement scopes no)
  | While loop -> While { loop with while_test = expression scopes loop.while_test; while_body = statement scopes loop.while_body }
  | For loop ->
    let inner = enter scopes loop.for_names in
    For
      {
        loop with
        for_init = statement inner loop.for_init;
        for_test = (match loop.for_test with Tested tree -> Ast.Tested (expression inner tree) | Always -> Always);
        for_update = (match loop.for_update with Updated tree -> Ast.Updated (expression inner tree) | No_update -> No_update);
        for_body = statement inner loop.for_body;
      }
  | For_of loop ->
    let inner = enter scopes loop.for_of_names in
    (* The iterable is read outside the loop's scope. *)
    For_of
      {
        loop with
        for_of_pattern = pattern inner loop.for_of_pattern;
        for_of_iterable = expression scopes loop.for_of_iterable;
        for_of_body = statement inner loop.for_of_body;
      }
  | Block_statement tree_block -> Block_statement (block scopes tree_block)
  | Return tree -> Return (expression scopes tree)
  | Throw (tree, site) -> Throw (expression scopes tree, site)
  | Switch switch ->
    let inner = match switch.switch_scoping with Scoped names -> enter scopes names | Unscoped -> scopes in
    let case (each : Ast.case) : Ast.case =
      {
        case_test = (match each.case_test with Matches tree -> Ast.Matches (expression inner tree) | Otherwise -> Otherwise);
        case_statements = Rlist.map each.case_statements (statement inner);
      }
    in
    (* The discriminant is read outside the cases' scope. *)
    Switch { switch with switch_discriminant = expression scopes switch.switch_discriminant; switch_cases = Rlist.map switch.switch_cases case }
  | Try { block = tried; handler; finalizer } ->
    let handler : Ast.handler =
      match handler with
      | Caught clause ->
        let inner = match clause.catch_parameter with Bound _ -> enter scopes clause.catch_names | Unbound -> scopes in
        Caught
          {
            clause with
            catch_parameter = (match clause.catch_parameter with Bound bound -> Ast.Bound (pattern inner bound) | Unbound -> Unbound);
            catch_body = block inner clause.catch_body;
          }
      | Uncaught -> Uncaught
    in
    let finalizer : Ast.finalizer = match finalizer with Finally final_block -> Finally (block scopes final_block) | No_finally -> No_finally in
    Try { block = block scopes tried; handler; finalizer }
  | Labelled (label, body) -> Labelled (label, statement scopes body)
  | (Break _ | Continue _ | Empty) as unchanged -> unchanged

and declarator (scopes : scopes) (given : Ast.declarator) : Ast.declarator =
  {
    given with
    declarator_init = (match given.declarator_init with Initialized tree -> Ast.Initialized (expression scopes tree) | Uninitialized -> Uninitialized);
    declarator_pattern = pattern scopes given.declarator_pattern;
  }

(* One case for each expression form: long, as a dispatcher is. *)
and expression (scopes : scopes) (tree : Ast.expression) : Ast.expression =
  let each = expression scopes in
  match tree with
  | (Number _ | Text _ | Boolean _ | Null | Undefined) as unchanged -> unchanged
  | Template (texts, parts, places) -> Template (texts, Rlist.map parts each, places)
  | Name (name, _, site) -> Name (name, slot scopes name, site)
  | Array_lit (items, at) -> Array_lit (Rlist.map items (element scopes), at)
  | Object_lit parts ->
    Object_lit
      (Rlist.map parts (fun (part : Ast.object_part) : Ast.object_part ->
           match part with
           | Field p -> Field { p with property_value = each p.property_value }
           | Object_spread (spread, site) -> Object_spread (each spread, site)))
  | Unary (operator, left, site) -> Unary (operator, each left, site)
  | Binary (operator, left, right, site) -> Binary (operator, each left, each right, site)
  | Logical (operator, left, right) -> Logical (operator, each left, each right)
  | Conditional (test, yes, no) -> Conditional (each test, each yes, each no)
  | Assign (assigned, operator, value, site) -> Assign (target scopes assigned, operator, each value, site)
  | Update (assigned, step, fixity, site) -> Update (target scopes assigned, step, fixity, site)
  | Member (object_, key, site) -> Member (each object_, key, site)
  | Index (object_, key, site) -> Index (each object_, each key, site)
  | Call (callee, arguments, site) -> Call (each callee, Rlist.map arguments (element scopes), site)
  | Function definition -> Function (fun_ scopes definition)
  | Optional_member (object_, key, site) -> Optional_member (each object_, key, site)
  | Optional_index (object_, key, site) -> Optional_index (each object_, each key, site)
  | Optional_call (callee, arguments, site) -> Optional_call (each callee, Rlist.map arguments (element scopes), site)
  | Chain chain -> Chain (each chain)
  | New (callee, arguments, site) -> New (each callee, Rlist.map arguments (element scopes), site)
  | Instance (classes, methods) -> Instance (classes, each methods)
  | Instance_of (value, class_, name, site) -> Instance_of (each value, each class_, name, site)
  | Destructure (assigned, value, site) -> Destructure (pattern scopes assigned, each value, site)

and element (scopes : scopes) (given : Ast.element) : Ast.element =
  match given with Single tree -> Single (expression scopes tree) | Spread (tree, site) -> Spread (expression scopes tree, site)

(* A function's parameters and body are read inside its own scope. *)
and fun_ (scopes : scopes) (definition : Ast.function_definition) : Ast.function_definition =
  let inner = enter scopes definition.function_names in
  let parameter (given : Ast.parameter) : Ast.parameter =
    { parameter_pattern = pattern inner given.parameter_pattern; parameter_default = pattern_default inner given.parameter_default }
  in
  {
    definition with
    function_binding =
      (match definition.function_binding with
       | Plain -> Plain
       | Patterned { items; rest } -> Ast.Patterned { items = Rlist.map items parameter; rest = pattern_rest inner rest });
    function_statements = Rlist.map definition.function_statements (statement inner);
  }

and pattern (scopes : scopes) (given : Ast.pattern) : Ast.pattern =
  match given with
  | Leaf assigned -> Leaf (target scopes assigned)
  | Array_pattern (items, rest) ->
    let item (each : Ast.array_item) : Ast.array_item =
      match each with Hole -> Hole | Item (inner, default) -> Item (pattern scopes inner, pattern_default scopes default)
    in
    Array_pattern (Rlist.map items item, pattern_rest scopes rest)
  | Object_pattern (properties, rest) ->
    let property (each : Ast.property_pattern) : Ast.property_pattern =
      {
        each with
        property_pattern_pattern = pattern scopes each.property_pattern_pattern;
        property_pattern_default = pattern_default scopes each.property_pattern_default;
      }
    in
    Object_pattern (Rlist.map properties property, pattern_rest scopes rest)

and pattern_default (scopes : scopes) (given : Ast.default) : Ast.default =
  match given with Defaulted tree -> Defaulted (expression scopes tree) | No_default -> No_default

and pattern_rest (scopes : scopes) (given : Ast.rest) : Ast.rest =
  match given with Rest_of inner -> Rest_of (pattern scopes inner) | No_rest -> No_rest

and target (scopes : scopes) (assigned : Ast.target) : Ast.target =
  match assigned with
  | To_name (name, _, site) -> To_name (name, slot scopes name, site)
  | To_member (object_, key) -> To_member (expression scopes object_, key)
  | To_index (object_, key) -> To_index (expression scopes object_, expression scopes key)

let program (tree : Ast.program) (library : Ast.library) : Ast.program =
  block { frames = []; builtin_names = frame (Ast.global_names_of library) } tree
