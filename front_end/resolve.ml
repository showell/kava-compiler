(* Cut over from the transpiler's output for js/roc/Resolve.roc at commit
   598d741; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* Resolve: the parsed tree with each name's slot placed. A name is local
   (how many scopes out it was declared, and its index among that scope's
   names), global (one of the library's names) or undeclared. ScopeLayout
   gave every scope its names as the parser read them; this pass looks
   them up, and gives each scope it enters a base and each local slot its
   binding (docs/MIDDLE_TYPES.md, F7). It is pure and total: it raises
   nothing, and its one counter, the next scope's base, lives in one call
   of [program]. *)

module Places = Map.Make (String)

(* A tree with every name's slot placed, the parser's class table beside
   it (F8), and the count its binding ids lie below (F7). resolve.mli makes
   it private, so [program] alone makes one, and the printer takes nothing
   else. *)
type resolved_program = { tree : Ast.program; classes : Class_desugaring.class_table; binding_count : int; statement_starts : int list; function_count : int }

(* A scope Resolve entered: its names' indexes, and its base (F7). *)
type frame = { places : int Places.t; base : Binding.t }

(* The scopes around a node: the frames, innermost first, and outside them
   all the library's names; and the next scope's base, one counter for the
   program, so each scope's bindings follow the last one's. *)
type scopes = { frames : frame list; globals : int Places.t; next_base : Binding.t ref }

(* A scope's names, each with its index; a name listed twice keeps its
   first index. *)
let frame (names : string list) : int Places.t =
  let places, _ =
    List.fold_left
      (fun (places, index) name -> ((if Places.mem name places then places else Places.add name index places), index + 1))
      (Places.empty, 0) names
  in
  places

(* The scopes inside a new scope of these names, and its base: the next
   one, past which the counter moves by the names' count. *)
let enter (scopes : scopes) (names : string list) : scopes * Binding.t =
  let base = !(scopes.next_base) in
  scopes.next_base := Binding.nth base (List.length names);
  ({ scopes with frames = { places = frame names; base } :: scopes.frames }, base)

(* The scopes inside a scope that may be absent (a block's, a switch's,
   a catch clause's), and the scope with its base minted; an absent one
   has none. *)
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

let rec block (scopes : scopes) (block : Ast.block) : Ast.block =
  let inner, scope = entered_scope scopes block.scope in
  { block with scope; statements = Long_lists.map (statement inner) block.statements }

(* One case for each statement form: long, as a dispatcher is. *)
and statement (scopes : scopes) (source : Ast.statement) : Ast.statement =
  match source with
  | Expression tree -> Expression (expression scopes tree)
  | Declare (binding, declarations) -> Declare (binding, Long_lists.map (declarator scopes) declarations)
  | Function_declaration declared ->
    Function_declaration { definition = function_definition scopes declared.definition; slot = slot scopes declared.definition.name }
  | If (test, yes, no) -> If (expression scopes test, statement scopes yes, statement scopes no)
  | While loop -> While { loop with test = expression scopes loop.test; body = statement scopes loop.body }
  | For loop ->
    let inner, base = enter scopes loop.names in
    For
      {
        loop with
        base;
        init = statement inner loop.init;
        test = Option.map (expression inner) loop.test;
        update = Option.map (expression inner) loop.update;
        body = statement inner loop.body;
      }
  | For_of loop ->
    let inner, base = enter scopes loop.names in
    (* The iterable is read outside the loop's scope. *)
    For_of
      {
        loop with
        base;
        pattern = pattern inner loop.pattern;
        iterable = expression scopes loop.iterable;
        body = statement inner loop.body;
      }
  | Block_statement inner -> Block_statement (block scopes inner)
  | Return tree -> Return (expression scopes tree)
  | Throw (tree, site) -> Throw (expression scopes tree, site)
  | Switch switch ->
    let inner, scope = entered_scope scopes switch.scope in
    let case (each : Ast.case) : Ast.case =
      {
        test = Option.map (expression inner) each.test;
        statements = Long_lists.map (statement inner) each.statements;
      }
    in
    (* The discriminant is read outside the cases' scope. *)
    Switch { switch with scope; discriminant = expression scopes switch.discriminant; cases = Long_lists.map case switch.cases }
  | Try { block = tried; handler; finalizer } ->
    let handler =
      match handler with
      | Some (clause : Ast.catch_clause) ->
        let inner, bound =
          match clause.bound with
          | Some (bound, declared) ->
            let inner, base = enter scopes declared.names in
            (inner, Some (pattern inner bound, { declared with base }))
          | None -> (scopes, None)
        in
        Some { clause with bound; body = block inner clause.body }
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

(* One case for each expression form: long, as a dispatcher is. The left
   spine (a binary or logical chain's left operands, a member, index or call
   chain's receivers, a Chain's inside) is walked as the parser builds it,
   by a loop: [down] goes to the spine's foot, keeping each node above as
   the function that rebuilds it around its resolved left side, innermost
   first, and the foot's resolved tree is rebuilt up through them. So a
   chain as long as the program (200,000 `+`s) never deepens the stack;
   every other child is resolved by recursion, its depth the parser's
   nesting, which the parser bounds. *)
and expression (scopes : scopes) (tree : Ast.expression) : Ast.expression =
  let each = expression scopes in
  let rec down (tree : Ast.expression) (above : (Ast.expression -> Ast.expression) list) : Ast.expression =
    let up foot = List.fold_left (fun built rebuild -> rebuild built) foot above in
    match tree with
    | Binary binary -> down binary.left ((fun left -> Binary { binary with left; right = each binary.right }) :: above)
    | Logical (operator, left, right) -> down left ((fun left -> Logical (operator, left, each right)) :: above)
    | Member member -> down member.receiver ((fun receiver -> Member { member with receiver }) :: above)
    | Index index -> down index.receiver ((fun receiver -> Index { index with receiver; key = each index.key }) :: above)
    | Call call -> down call.callee ((fun callee -> Call { call with callee; arguments = Long_lists.map (element scopes) call.arguments }) :: above)
    | Optional_member member -> down member.receiver ((fun receiver -> Optional_member { member with receiver }) :: above)
    | Optional_index index -> down index.receiver ((fun receiver -> Optional_index { index with receiver; key = each index.key }) :: above)
    | Optional_call call ->
      down call.callee ((fun callee -> Optional_call { call with callee; arguments = Long_lists.map (element scopes) call.arguments }) :: above)
    | Chain chain -> down chain ((fun chain -> Chain chain) :: above)
    | (Number _ | Text _ | Boolean _ | Null | Undefined) as unchanged -> up unchanged
    | Template (texts, parts, places) -> up (Template (texts, Long_lists.map each parts, places))
    | Name (name, _, site) -> up (Name (name, slot scopes name, site))
    | Array_lit (items, position) -> up (Array_lit (Long_lists.map (element scopes) items, position))
    | Object_lit (parts, position) ->
      up
        (Object_lit
           ( parts |> Long_lists.map (fun (part : Ast.object_part) : Ast.object_part ->
                match part with
                | Field p -> Field { p with value = each p.value }
                | Object_spread (spread, site) -> Object_spread (each spread, site)),
             position ))
    | Unary unary -> up (Unary { unary with operand = each unary.operand })
    | Conditional (test, yes, no) -> up (Conditional (each test, each yes, each no))
    | Assign assign -> up (Assign { assign with target = target scopes assign.target; value = each assign.value })
    | Update update -> up (Update { update with target = target scopes update.target })
    | Function definition -> up (Function (function_definition scopes definition))
    | New (callee, arguments, site) -> up (New (each callee, Long_lists.map (element scopes) arguments, site))
    | Instance (classes, methods) -> up (Instance (classes, each methods))
    | Instance_of (value, class_expression, name, site) -> up (Instance_of (each value, each class_expression, name, site))
    | Destructure (assigned, value, site) -> up (Destructure (pattern scopes assigned, each value, site))
  in
  down tree []

and element (scopes : scopes) (given : Ast.element) : Ast.element =
  match given with Single tree -> Single (expression scopes tree) | Spread (tree, site) -> Spread (expression scopes tree, site)

(* A function's parameters and body are read inside its own scope. *)
and function_definition : 'name. scopes -> 'name Ast.function_shape -> 'name Ast.function_shape =
 fun scopes definition ->
  let inner, base = enter scopes definition.locals in
  {
    definition with
    base;
    parameters =
      {
        definition.parameters with
        binding =
          (match definition.parameters.binding with
           | Plain -> Plain
           | Patterned { items; rest } -> Ast.Patterned { items = Long_lists.map (defaulted_pattern inner) items; rest = Option.map (pattern inner) rest });
      };
    statements = Long_lists.map (statement inner) definition.statements;
  }

and pattern (scopes : scopes) (given : Ast.pattern) : Ast.pattern =
  match given with
  | Leaf assigned -> Leaf (target scopes assigned)
  | Array_pattern (items, rest) ->
    let item (each : Ast.array_item) : Ast.array_item =
      match each with Hole -> Hole | Item item -> Item (defaulted_pattern scopes item)
    in
    Array_pattern (Long_lists.map item items, Option.map (pattern scopes) rest)
  | Object_pattern (properties, rest) ->
    let property (each : Ast.property_pattern) : Ast.property_pattern =
      { each with value = defaulted_pattern scopes each.value }
    in
    Object_pattern (Long_lists.map property properties, Option.map (pattern scopes) rest)

and defaulted_pattern (scopes : scopes) ({ pattern = bound; default } : Ast.defaulted_pattern) : Ast.defaulted_pattern =
  { pattern = pattern scopes bound; default = Option.map (expression scopes) default }

and target (scopes : scopes) (assigned : Ast.target) : Ast.target =
  match assigned with
  | To_name (name, _, site) -> To_name (name, slot scopes name, site)
  | To_member (receiver, key) -> To_member (expression scopes receiver, key)
  | To_index target -> To_index { target with receiver = expression scopes target.receiver; key = expression scopes target.key }

let program (parsed : Parser.parsed_program) (library : Ast.library) : resolved_program =
  let next_base = ref Binding.first in
  let tree = block { frames = []; globals = frame (Ast.global_names library); next_base } parsed.tree in
  if List.compare_lengths parsed.statement_starts tree.statements <> 0 then invalid_arg "Resolve.program: a start for each top-level statement";
  { tree; classes = parsed.classes; binding_count = Binding.to_int !next_base; statement_starts = parsed.statement_starts; function_count = parsed.function_count }
