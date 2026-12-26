module Places = Map.Make (String)

type 'w resolved = { tree : 'w Ast.source_written_program; binding_count : int; function_count : int }

type resolved_program = Ast.kava resolved

type js_resolved_program = Ast.js resolved

let with_tree (resolved : 'a resolved) (tree : 'b Ast.source_written_program) : 'b resolved = { resolved with tree }

type frame = { places : int Places.t; base : Binding.t }

type scopes = { frames : frame list; globals : int Places.t; next_base : Binding.t ref }

let frame (names : string list) : int Places.t =
  let places, _ =
    List.fold_left
      (fun (places, index) name -> ((if Places.mem name places then places else Places.add name index places), index + 1))
      (Places.empty, 0) names
  in
  places

let enter (scopes : scopes) (names : string list) : scopes * Binding.t =
  let base = !(scopes.next_base) in
  scopes.next_base := Binding.nth base (List.length names);
  ({ scopes with frames = { places = frame names; base } :: scopes.frames }, base)

let entered_scope (scopes : scopes) (scope : Ast.scope option) : scopes * Ast.scope option =
  match scope with
  | Some declared ->
    let inner, base = enter scopes declared.names in
    (inner, Some { declared with base })
  | None -> (scopes, None)

let slot (scopes : scopes) (name : string) : Ast.slot =
  let rec find hops frames =
    match frames with
    | { places; base } :: outer -> (
      match Places.find_opt name places with
      | Some index -> Ast.Local { hops; index; binding = Binding.nth base index }
      | None -> find (hops + 1) outer)
    | [] -> ( match Places.find_opt name scopes.globals with Some index -> Ast.Global index | None -> Ast.Undeclared)
  in
  find 0 scopes.frames

let rec block (scopes : scopes) (block : Ast.js_block) : Ast.js_block =
  let inner, scope = entered_scope scopes block.scope in
  { block with scope; statements = Long_lists.map (statement inner) block.statements }

and statement (scopes : scopes) (source : Ast.js_statement) : Ast.js_statement =
  match source with
  | Expression tree -> Expression (expression scopes tree)
  | Effect w -> Effect (write scopes w)
  | Declare (binding, declarations) -> Declare (binding, Long_lists.map (declarator scopes) declarations)
  | Declare_owned owned -> (
    let resolved = declarator scopes (Ast.owned_declarator owned) in
    match resolved.pattern with
    | Leaf (To_name (_, slot, _)) -> Declare_owned { owned with slot; value = resolved.init }
    | _ -> invalid_arg "Resolve: an owned declaration declares a name")
  | Function_declaration declared ->
    Function_declaration { definition = function_definition scopes declared.definition; slot = slot scopes declared.definition.name }
  | If (test, yes, no) -> If (expression scopes test, statement scopes yes, statement scopes no)
  | While loop ->
    let order : Ast.js_test_placement = match loop.order with Test_first clauses -> Test_first (loop_clauses ~outer:scopes ~inner:scopes clauses) | Test_after -> Test_after in
    While { loop with test = expression scopes loop.test; order; body = statement scopes loop.body }
  | For loop ->
    let inner, base = enter scopes loop.names in
    For
      {
        loop with
        base;
        init = statement inner loop.init;
        test = Option.map (expression inner) loop.test;
        update = Option.map (fun (u : Ast.js_loop_update) : Ast.js_loop_update -> match u with Stepped_by w -> Stepped_by (write inner w) | Evaluated e -> Evaluated (expression inner e)) loop.update;
        clauses = loop_clauses ~outer:scopes ~inner loop.clauses;
        body = statement inner loop.body;
      }
  | For_of loop ->
    let inner, base = enter scopes loop.names in
    For_of
      {
        loop with
        base;
        pattern = pattern inner loop.pattern;
        iterable = expression scopes loop.iterable;
        clauses = loop_clauses ~outer:scopes ~inner loop.clauses;
        body = statement inner loop.body;
      }
  | Block_statement inner -> Block_statement (block scopes inner)
  | Return tree -> Return (expression scopes tree)
  | Switch switch ->
    let inner, scope = entered_scope scopes switch.scope in
    let case (each : Ast.js_case) : Ast.js_case =
      {
        test = Option.map (expression inner) each.test;
        statements = Long_lists.map (statement inner) each.statements;
      }
    in
    Switch { switch with scope; discriminant = expression scopes switch.discriminant; cases = Long_lists.map case switch.cases }
  | Labelled (label, body) -> Labelled (label, statement scopes body)
  | (Break _ | Continue _ | Empty) as unchanged -> unchanged

and declarator (scopes : scopes) (given : Ast.js_declarator) : Ast.js_declarator =
  {
    given with
    init = Option.map (given_value scopes) given.init;
    pattern = pattern scopes given.pattern;
  }

and expression (scopes : scopes) (tree : Ast.js_expression) : Ast.js_expression =
  let each = expression scopes in
  let rec down (tree : Ast.js_expression) (above : (Ast.js_expression -> Ast.js_expression) list) : Ast.js_expression =
    let up foot = List.fold_left (fun built rebuild -> rebuild built) foot above in
    match tree with
    | Binary binary -> down binary.left ((fun left -> Binary { binary with left; right = each binary.right }) :: above)
    | Logical (operator, left, right) -> down left ((fun left -> Logical (operator, left, each right)) :: above)
    | Member member -> down member.receiver ((fun receiver -> Member { member with receiver }) :: above)
    | Index index -> down index.receiver ((fun receiver -> Index { index with receiver; key = each index.key }) :: above)
    | Call call -> down call.callee ((fun callee -> Call { call with callee; arguments = Long_lists.map (argument scopes) call.arguments }) :: above)
    | Optional_member member -> down member.receiver ((fun receiver -> Optional_member { member with receiver }) :: above)
    | Optional_index index -> down index.receiver ((fun receiver -> Optional_index { index with receiver; key = each index.key }) :: above)
    | Optional_call call ->
      down call.callee ((fun callee -> Optional_call { call with callee; arguments = Long_lists.map (argument scopes) call.arguments }) :: above)
    | Chain chain -> down chain ((fun chain -> Chain chain) :: above)
    | (Number _ | Text _ | Boolean _ | Null | Undefined) as unchanged -> up unchanged
    | Template (texts, parts, places) -> up (Template (texts, Long_lists.map each parts, places))
    | Name (name, _, site) -> up (Name (name, slot scopes name, site))
    | Array_lit (items, position) -> up (Array_lit (Long_lists.map (element scopes) items, position))
    | Object_lit (parts, position) ->
      up
        (Object_lit
           ( parts |> Long_lists.map (fun (part : Ast.js_object_part) : Ast.js_object_part ->
                match part with
                | Field p -> Field { p with value = each p.value }
                | Object_spread (spread, site) -> Object_spread (each spread, site)),
             position ))
    | Unary unary -> up (Unary { unary with operand = each unary.operand })
    | Conditional (test, yes, no) -> up (Conditional (each test, each yes, each no))
    | Written (Nested w) -> up (Written (Nested (write scopes w)))
    | Function definition -> up (Function (function_definition scopes definition))
  in
  down tree []

and write (scopes : scopes) (given : Ast.js_write) : Ast.js_write =
  match given with
  | Assign assign -> Assign { assign with target = target scopes assign.target; value = given_value scopes assign.value }
  | Update update -> Update { update with target = target scopes update.target }
  | Destructure (assigned, value, site) -> Destructure (pattern scopes assigned, given_value scopes value, site)

and element (scopes : scopes) (given : Ast.js_element) : Ast.js_element =
  match given with Single tree -> Single (expression scopes tree) | Spread (tree, site) -> Spread (expression scopes tree, site)

and argument (scopes : scopes) (given : Ast.js_argument) : Ast.js_argument =
  match given with
  | Single tree -> Single (expression scopes tree)
  | Spread (tree, site) -> Spread (expression scopes tree, site)
  | Handed_argument tree -> Handed_argument (expression scopes tree)
  | Inout_argument tree -> Inout_argument (expression scopes tree)
  | Lent_argument { place; at } -> Lent_argument { place = expression scopes place; at }

and function_definition : 'name. scopes -> 'name Ast.js_function_shape -> 'name Ast.js_function_shape =
 fun scopes definition ->
  let inner, base = enter scopes definition.locals in
  {
    definition with
    base;
    parameters =
      {
        each =
          Long_lists.map
            (fun (parameter : Ast.js_parameter) : Ast.js_parameter ->
              match parameter with
              | Named_parameter named -> Named_parameter { named with slot = slot inner named.name; default = Option.map (given_value inner) named.default }
              | Destructured_parameter ({ pattern = given; default; _ } as destructured) ->
                Destructured_parameter { destructured with pattern = pattern inner given; default = Option.map (given_value inner) default })
            definition.parameters.each;
        rest =
          Option.map
            (fun (rest : Ast.js_rest) : Ast.js_rest ->
              match rest with Named_rest named -> Named_rest { named with slot = slot inner named.name } | Destructured_rest ({ pattern = given; _ } as destructured) -> Destructured_rest { destructured with pattern = pattern inner given })
            definition.parameters.rest;
      };
    cost = Option.map (claim inner) definition.cost;
    contract = Long_lists.map (fun (each : Ast.js_contract_clause) : Ast.js_contract_clause -> { each with condition = expression inner each.condition }) definition.contract;
    statements = Long_lists.map (statement inner) definition.statements;
  }

and loop_clauses ~outer ~inner (given : Ast.js_loop_clauses) : Ast.js_loop_clauses =
  { cost = Option.map (claim outer) given.cost; invariants = Long_lists.map (fun (each : Ast.js_invariant) : Ast.js_invariant -> { each with condition = expression inner each.condition }) given.invariants }

and claim (scopes : scopes) (given : Ast.js_claim) : Ast.js_claim =
  match given.over with Constant -> given | Over over -> { given with over = Over { over with size = expression scopes over.size } }

and pattern (scopes : scopes) (given : Ast.js_pattern) : Ast.js_pattern =
  match given with
  | Leaf assigned -> Leaf (target scopes assigned)
  | Array_pattern (items, rest) ->
    let item (each : Ast.js_array_item) : Ast.js_array_item =
      match each with Hole -> Hole | Item item -> Item (defaulted_pattern scopes item)
    in
    Array_pattern (Long_lists.map item items, Option.map (pattern scopes) rest)
  | Object_pattern (properties, rest) ->
    let property (each : Ast.js_property_pattern) : Ast.js_property_pattern =
      { each with value = defaulted_pattern scopes each.value }
    in
    Object_pattern (Long_lists.map property properties, Option.map (pattern scopes) rest)

and defaulted_pattern (scopes : scopes) ({ pattern = bound; default } : Ast.js_defaulted_pattern) : Ast.js_defaulted_pattern =
  { pattern = pattern scopes bound; default = Option.map (given_value scopes) default }

and given_value (scopes : scopes) (value : Ast.js_value) : Ast.js_value =
  match value with Plain_value tree -> Plain_value (expression scopes tree) | Handed_value tree -> Handed_value (expression scopes tree)

and target (scopes : scopes) (assigned : Ast.js_target) : Ast.js_target =
  match assigned with
  | To_name (name, _, site) -> To_name (name, slot scopes name, site)
  | To_member (receiver, key) -> To_member (expression scopes receiver, key)
  | To_index target -> To_index { target with receiver = expression scopes target.receiver; key = expression scopes target.key }

let program (parsed : Parser.parsed_program) (library : Ast.library) : js_resolved_program =
  let next_base = ref Binding.first in
  let outermost = { frames = []; globals = frame (Ast.global_names library); next_base } in
  let inner, scope = entered_scope outermost parsed.tree.scope in
  let item (each : Ast.js_item) : Ast.js_item =
    match each with
    | Statement source -> Statement (statement inner source)
    | Expect expected -> Expect { expected with condition = expression inner expected.condition }
    | Type_alias alias -> Type_alias alias
  in
  let tree = { parsed.tree with scope; items = Long_lists.map item parsed.tree.items } in
  { tree; binding_count = Binding.to_int !next_base; function_count = parsed.function_count }
