(* The walk of the ownership rules over the program's tree:
   ownership_walk.mli says what it is. Roc oracle: KavaOwnershipWalk. *)

open Ownership_paths
open Ownership_names

let entered (flow : flow) scope : flow = { flow with walk = scope_entered flow.walk scope }

let jump_paths jumps = Long_lists.map (fun (jump : jump) -> jump.path) jumps

(* A name declared by a pattern: live again, with no assignment's checks. *)
let name_renewed ~name:_ ~slot ~at:_ (flow : flow) : flow =
  match variable slot with Some binding -> { flow with path = renew flow.path binding } | None -> flow

let rec block (code : Ast.block) (flow : flow) : out =
  match code.scope with
  | Some declared ->
    let scope = Ownership_scopes.scope declared.base declared.names in
    prune_out (statements code.statements (entered flow scope)) scope
  | None -> statements code.statements flow

(* The statements in order, the scope's owned names and functions met
   first (a function declaration is hoisted, and a closure in it may take an
   owned name declared after it). *)
and statements codes (flow : flow) : out =
  let outer_walk = flow.walk in
  let rec each (flow : flow) jumps_newest_first codes =
    match codes with
    | [] -> { falls = Some flow.path; jumps = List.rev jumps_newest_first }
    | code :: rest -> (
      let out = statement code flow in
      let jumps_newest_first = List.rev_append out.jumps jumps_newest_first in
      match next_flow out outer_walk with
      | Some next -> each next jumps_newest_first rest
      | None -> { falls = None; jumps = List.rev jumps_newest_first })
  in
  each (Ownership_scopes.hoisted_flow codes flow) [] codes

(* One case for each statement form: long, as a dispatcher is. *)
and statement (code : Ast.statement) (flow : flow) : out =
  match code with
  | Expression tree -> falling (expression tree Lent flow)
  | Declare (kind, declarators) ->
    falling
      (List.fold_left
         (fun (flow : flow) (declarator : Ast.declarator) ->
           (* T1: an owned declaration's value is new; Q8: a plain one's isn't an
              `): own` result, but for the program's own top-level names. *)
           (match (declarator.pattern, declarator.init) with
            | Leaf (To_name (name, slot, name_at)), Some tree -> (
              match Option.bind (variable slot) (tracked flow.path) with
              | Some ({ mode = Owned | Owned_const; _ } as held) -> Ownership_fresh.transfer ~into:("`" ^ name ^ "`") tree held.shape ~at:declarator.position flow
              | _ when is_made_once flow.walk name_at -> ()
              | _ ->
                (* Q8: a plain name given an `): own` result. *)
                let word = match kind with Let -> "let" | Const | Self_name -> "const" in
                Ownership_fresh.plain_bound ~name ~fix:(Printf.sprintf "`own %s %s = ...`" word name) tree ~at:declarator.position flow)
            | _ -> ());
           let flow = match declarator.init with Some tree -> expression tree (Moved (pattern_into declarator.pattern)) flow | None -> flow in
           pattern_declared declarator.pattern flow)
         flow declarators)
  | Function_declaration { definition; _ } -> falling (function_made definition flow None)
  | If (test, yes, no) ->
    let tested = expression test Test flow in
    let consequent_out = statement yes tested in
    let alternate_out = statement no tested in
    { falls = join_falls (Long_lists.append (falls_paths consequent_out) (falls_paths alternate_out));
      jumps = Long_lists.append consequent_out.jumps alternate_out.jumps }
  | While loop -> while_statement loop flow
  | For loop -> stepped_loop_out loop flow
  | For_of loop -> item_loop_out loop flow
  | Block_statement inner -> block inner flow
  | Return tree ->
    (* T4: a function declared `): own T` returns a new value. *)
    (match flow.walk.result with
     | Some { is_owned = true; shape; _ } ->
       let at = match Ownership_holds.first_place tree with Some place -> place | None -> Lexer.{ line = 0; column = 0; offset = 0; origin = Desugared } in
       Ownership_fresh.transfer ~into:"this function's `own` result" tree shape ~at flow
     | _ -> ());
    let _given : flow = expression tree (Moved Returned) flow in
    { falls = None; jumps = [] }
  | Throw (tree, _) ->
    let _given : flow = expression tree (Moved Thrown) flow in
    { falls = None; jumps = [] }
  | Try tried -> try_statement tried flow
  | Switch switched -> switch_statement switched flow
  | Break label -> { falls = None; jumps = [ { kind = Breaks; label; path = flow.path } ] }
  | Continue label -> { falls = None; jumps = [ { kind = Continues; label; path = flow.path } ] }
  | Labelled (label, body) ->
    let out = statement body flow in
    let is_mine (jump : jump) : bool = jump.kind = Breaks && jump.label = Some label in
    { falls = join_falls (Long_lists.append (falls_paths out) (jump_paths (List.filter is_mine out.jumps)));
      jumps = List.filter (fun jump -> not (is_mine jump)) out.jumps }
  | Empty -> falling flow

and while_statement (loop : Ast.while_loop) (flow : flow) : out =
  let labels = loop.labels in
  let pass (head : flow) : pass =
    match loop.order with
    | Test_first ->
      let tested = expression loop.test Test head in
      let out = statement loop.body tested in
      { leaving_paths = [ tested.path ]; back_paths = falls_paths out; out }
    | Test_after -> (
      let out = statement loop.body head in
      match join_falls (Long_lists.append (falls_paths out) (continue_paths labels out.jumps)) with
      | Some path ->
        let tested = expression loop.test Test { head with path } in
        { leaving_paths = [ tested.path ]; back_paths = [ tested.path ]; out = { out with jumps = jumps_kept labels out.jumps } }
      | None -> { leaving_paths = []; back_paths = []; out })
  in
  loop_out ~entry:flow ~labels ~pass

and stepped_loop_out (loop : Ast.for_loop) (flow : flow) : out =
  let scope = Ownership_scopes.scope loop.base loop.names in
  let inside = entered flow scope in
  let labels = loop.labels in
  let started = statement loop.init inside in
  match next_flow started inside.walk with
  | None -> prune_out started scope
  | Some begun ->
    let pass (head : flow) : pass =
      let tested = match loop.test with Some tree -> expression tree Test head | None -> head in
      let body = statement loop.body tested in
      let reached = Long_lists.append (falls_paths body) (continue_paths labels body.jumps) in
      let leaving = match loop.test with Some _ -> [ tested.path ] | None -> [] in
      let kept = { body with jumps = jumps_kept labels body.jumps } in
      match join_falls reached with
      | Some path ->
        let before_step : flow = { head with path } in
        let stepped = match loop.update with Some tree -> expression tree Lent before_step | None -> before_step in
        { leaving_paths = leaving; back_paths = [ stepped.path ]; out = kept }
      | None -> { leaving_paths = leaving; back_paths = []; out = kept }
    in
    prune_out (loop_out ~entry:begun ~labels ~pass) scope

and item_loop_out (loop : Ast.for_of_loop) (flow : flow) : out =
  let walked = expression loop.iterable Lent flow in
  let scope = Ownership_scopes.scope loop.base loop.names in
  (* A held container's items are lent to the loop, each name bound. *)
  let items =
    match Ownership_holds.held loop.iterable flow with
    | Some held when not (Ownership_holds.are_items_values held.shape) ->
      (* A Map's walk gives its entries, `[key, value]`, which
         Ownership_scopes.items_declared takes apart by the Map's type. *)
      let items_shape =
        match held.shape with
        | Some (Map_of _) -> held.shape
        | _ -> Ownership_holds.reached_shape held.shape Item
      in
      Some ({ name = held.root.name; binding = held.root.binding } : container), items_shape
    | _ -> (None, None)
  in
  (match loop.pattern with
   | Leaf (To_name (_, slot, _)) -> (
     match variable slot with Some binding -> add_loop_item flow.walk binding loop.iterable | None -> ())
   | _ -> ());
  frozen_items_met loop walked;
  let pass (head : flow) : pass =
    let declared = pattern_declared loop.pattern head in
    let bound =
      match items with
      | Some container, shape -> Ownership_scopes.items_declared loop.pattern ~container ~shape declared
      | None, _ -> declared
    in
    let body = statement loop.body bound in
    { leaving_paths = [ head.path ]; back_paths = falls_paths body; out = body }
  in
  let out = prune_out (loop_out ~entry:(entered walked scope) ~labels:loop.labels ~pass) scope in
  walked_root_kept loop walked;
  out

(* An owned root a loop walks, or one lent for change to this function, is
   kept whole in the loop's body, its item live or not: never handed over
   nor lent for change (Ownership_freeze.root_handed; the owned-frees code
   review's finding 3), and the part walked, or what holds it, never
   dropped (Ownership_freeze.walked_dropped; finding 2), since the
   owned-frees lane frees a dropped or handed-over value. Asked once the
   body is walked, so A4's and A2's own refusals, more exact where they
   apply, come first. *)
and walked_root_kept (loop : Ast.for_of_loop) (flow : flow) =
  match Ownership_freeze.reached loop.iterable with
  | Undecided -> walked_undecided loop flow
  | Paths walked_paths -> List.iter (fun walked -> walked_path_kept loop walked flow) walked_paths

(* A loop walking what Ownership_freeze can't follow to its places, when it
   names a value held here (owned, or lent for change): refused, since no
   loan could hold what it walks while the body changes it. *)
and walked_undecided (loop : Ast.for_of_loop) (flow : flow) =
  let held = ref None in
  Tree_nodes.iter
    (fun node ->
      match (!held, node) with
      | None, An_expression (Name (name, slot, at)) -> (
        match Option.bind (variable slot) (tracked flow.path) with
        | Some { mode = Owned | Owned_const | In_out; _ } -> held := Some (name, at)
        | _ -> ())
      | _ -> ())
    [ Expression loop.iterable ];
  match !held with
  | None -> ()
  | Some (name, at) ->
    refuse at
      (Refusal_kinds.said Wrong
         (Printf.sprintf
            "kava can't tell what of `%s` the loop over `%s` walks, so it can't hold it while the loop runs: walk `%s` or a part of it by name (`for (const item of %s.items)`), or choose with if/else between two loops"
            name (Expression_text.spelling loop.iterable) name name))

and walked_path_kept (loop : Ast.for_of_loop) ((root, _) as walked) (flow : flow) =
    match tracked flow.path root with
    | Some { mode = Owned | Owned_const | In_out; name; _ } -> (
      match Ownership_freeze.root_handed ~root ~argument_hold:(Ownership_names.argument_hold flow.walk) [ loop.body ] with
      | Some (at, how) ->
        refuse at
          (Refusal_kinds.said Wrong
             (Printf.sprintf "%s hands `%s` over or lends it for change while a loop walks `%s`, which would free or change what the loop still walks: do it after the loop" how name
                (Expression_text.spelling loop.iterable)))
      | None -> (
        match Ownership_freeze.walked_dropped ~walked [ loop.body ] with
        | Some (at, what) ->
          refuse at
            (Refusal_kinds.said Wrong
               (Printf.sprintf "%s drops what a loop walks, `%s`, which would free it while the loop still walks it: do it after the loop" what
                  (Expression_text.spelling loop.iterable)))
        | None -> ()))
    | _ -> ()

(* A4: a for-of's array is unchanged while an item of it that can change
   is live (docs/ITEM_LOANS.md, A4; Ownership_freeze holds what changes a
   root). A scalar item is a copy, so it is no reason to freeze. *)
and frozen_items_met (loop : Ast.for_of_loop) (flow : flow) =
  match Ownership_freeze.reached loop.iterable with
  | Undecided -> ()
  | Paths frozen_paths -> List.iter (fun frozen -> frozen_path_met loop frozen flow) frozen_paths

and frozen_path_met (loop : Ast.for_of_loop) frozen (flow : flow) =
  (
    let rec path_shape (code : Ast.expression) : Kava_types.shape option =
      match code with
      | Name (_, slot, _) -> (
        match variable slot with
        | Some binding -> ( match tracked flow.path binding with Some held when held.shape <> None -> held.shape | _ -> declared_shape flow.walk binding)
        | None -> None)
      | Member { receiver; key; _ } | Optional_member { receiver; key; _ } -> Ownership_holds.reached_shape (path_shape receiver) (Field key)
      | Index { receiver; _ } | Optional_index { receiver; _ } -> Ownership_holds.reached_shape (path_shape receiver) Item
      | Chain inner -> path_shape inner
      (* Typing gives a conditional's arms one type, so the yes arm's shape
         is the conditional's. *)
      | Conditional (_, yes, _) -> path_shape yes
      | Call { callee = Member { receiver; key; _ }; _ } -> (
        match (path_shape receiver, key) with
        | Some (Map_of _ as map), "entries" -> Some map
        | Some (Map_of (_, value)), "values" -> Some (Array_of value)
        | Some (Map_of (key_shape, _)), "keys" -> Some (Array_of key_shape)
        | receiver_shape, _ when Ownership_holds.is_part_method key -> Ownership_holds.reached_shape receiver_shape (Got key)
        | _ -> None)
      | _ -> None
    in
    let iterable_shape = path_shape loop.iterable in
    (* A Map's key is a string or an integer (Kava_types.is_key), so a copy,
       whether or not the Map's type is declared. *)
    let is_map : bool =
      match (iterable_shape, loop.iterable) with
      | Some (Map_of _), _ -> true
      | _, Name (_, slot, _) -> ( match variable slot with Some binding -> is_untyped_map flow.walk binding | None -> false)
      | _ -> false
    in
    let item_shape : Kava_types.shape option =
      match iterable_shape with
      | Some (Map_of _) -> iterable_shape
      | Some Text -> Some Text
      | _ -> Ownership_holds.reached_shape iterable_shape Item
    in
    let rec named (pattern : Ast.pattern) (shape : Kava_types.shape option) found =
      match pattern with
      | Leaf (To_name (_, slot, _)) -> (
        match variable slot with Some binding when not (Ownership_holds.is_value shape) -> binding :: found | _ -> found)
      | Leaf _ -> found
      | Array_pattern (items, rest) ->
        let inner number : Kava_types.shape option =
          match shape with
          | Some (Map_of (key, value)) -> ( match number with 0 -> Some key | 1 -> Some value | _ -> None)
          | _ when is_map && number = 0 -> Some Text
          | _ when is_map -> None
          | _ -> Ownership_holds.reached_shape shape Item
        in
        let _, found =
          List.fold_left
            (fun (number, found) (item : Ast.array_item) ->
              match item with Item { pattern; _ } -> (number + 1, named pattern (inner number) found) | Hole -> (number + 1, found))
            (0, found) items
        in
        (match rest with Some inner_rest -> named inner_rest None found | None -> found)
      | Object_pattern (properties, rest) ->
        let found =
          List.fold_left
            (fun found (property : Ast.property_pattern) -> named property.value.pattern (Ownership_holds.reached_shape shape (Field property.key)) found)
            found properties
        in
        (match rest with Some inner_rest -> named inner_rest None found | None -> found)
    in
    match named loop.pattern item_shape [] with
    | [] -> ()
    | items -> (
      let changes = Ownership_freeze.changes ~frozen ~judged:(Ownership_freeze.flow_judged flow) [ loop.body ] in
      match Ownership_freeze.live_change ~items ~changes loop.body with
      | None -> ()
      | Some live ->
        let root_name = Expression_text.spelling loop.iterable in
        refuse live.change.at
          (Refusal_kinds.said Wrong
             (Printf.sprintf
                "%s changes `%s` while its item `%s` is still in use (line %d): make the change after the loop, or keep what you need of `%s` in a new value before it"
                live.change.what root_name live.item live.used_at.line live.item))))

and try_statement (code : Ast.try_statement) (flow : flow) : out =
  let spent_before = spent_count flow.walk in
  let tried = block code.block flow in
  let caught = caught_path ~tried ~flow ~spent_before in
  let handled =
    match code.handler with
    | Some clause ->
      let caught_flow : flow = { flow with path = caught } in
      let out =
        match clause.bound with
        | Some (bound, declared) ->
          let scope = Ownership_scopes.scope declared.base declared.names in
          let given = pattern_declared bound (entered caught_flow scope) in
          prune_out (block clause.body given) scope
        | None -> block clause.body caught_flow
      in
      { falls = join_falls (Long_lists.append (falls_paths tried) (falls_paths out)); jumps = Long_lists.append tried.jumps out.jumps }
    | None -> tried
  in
  match code.finalizer with
  | Some final_block ->
    let every = Long_lists.append (falls_paths handled) (jump_paths handled.jumps) in
    let final_out = block final_block { flow with path = join_all caught every } in
    let falls = match (handled.falls, final_out.falls) with Some _, Some path -> Some path | _ -> None in
    { falls; jumps = Long_lists.append handled.jumps final_out.jumps }
  | None -> handled

and switch_statement (code : Ast.switch_statement) (flow : flow) : out =
  let compared = expression code.discriminant Lent flow in
  let start, scope =
    match code.scope with
    | Some declared ->
      let scope = Ownership_scopes.scope declared.base declared.names in
      (entered compared scope, Some scope)
    | None -> (compared, None)
  in
  let tests = List.fold_left (fun tests (case : Ast.case) -> match case.test with Some tree -> expression tree Lent tests | None -> tests) start code.cases in
  let falling_paths, jumps_newest_first =
    List.fold_left
      (fun (falling_paths, jumps_newest_first) (case : Ast.case) ->
        let out = statements case.statements { tests with path = join_all tests.path falling_paths } in
        (falls_paths out, List.rev_append out.jumps jumps_newest_first))
      ([], []) code.cases
  in
  let jumps = List.rev jumps_newest_first in
  let is_mine (jump : jump) : bool = jump.kind = Breaks && jump.label = None in
  let leaving = Long_lists.append falling_paths (jump_paths (List.filter is_mine jumps)) in
  let has_default : bool = List.exists (fun (case : Ast.case) -> case.test = None) code.cases in
  let all_leaving = if has_default then leaving else Long_lists.append leaving [ tests.path ] in
  let out = { falls = join_falls all_leaving; jumps = List.filter (fun jump -> not (is_mine jump)) jumps } in
  match scope with Some scope -> prune_out out scope | None -> out

(* A pattern walked: [name_bound] for each name it binds, each default
   walked as a hand-over, a member's or an index's parts read. *)
and pattern_walked name_bound (code : Ast.pattern) (flow : flow) : flow =
  match code with
  | Leaf (To_name (name, slot, at)) -> name_bound ~name ~slot ~at flow
  | Leaf (To_member (receiver, _)) -> expression receiver Lent flow
  | Leaf (To_index { receiver; key; _ }) -> expression key Lent (expression receiver Lent flow)
  | Array_pattern (items, rest) ->
    let flow =
      List.fold_left
        (fun flow (item : Ast.array_item) ->
          match item with Item { pattern; default } -> pattern_walked name_bound pattern (default_walked pattern default flow) | Hole -> flow)
        flow items
    in
    (match rest with Some inner -> pattern_walked name_bound inner flow | None -> flow)
  | Object_pattern (properties, rest) ->
    let flow =
      List.fold_left
        (fun flow (property : Ast.property_pattern) ->
          pattern_walked name_bound property.value.pattern (default_walked property.value.pattern property.value.default flow))
        flow properties
    in
    (match rest with Some inner -> pattern_walked name_bound inner flow | None -> flow)

(* A pattern's names declared: each live, with no assignment's checks. *)
and pattern_declared code flow = pattern_walked name_renewed code flow

(* A pattern's names given values: each live again, or refused when it
   can't take one. *)
and pattern_assigned code flow = pattern_walked name_assigned code flow

(* A pattern's default, handed to the pattern it defaults: `const [a = s]
   = []` binds `s` to `a`. *)
and default_walked pattern default flow = match default with Some tree -> expression tree (Moved (pattern_into pattern)) flow | None -> flow

(* Where a value given to a pattern goes: a name's variable, or a
   destructuring's names. *)
and pattern_into (code : Ast.pattern) : Ownership_facts.into =
  match code with Leaf (To_name (_, slot, _)) -> Bound (variable slot) | _ -> Unpacked

(* A function made here: its body judged in a walk of its own, and each
   owned variable it captures taken by it, spent here. *)
and function_made : 'name. 'name Ast.function_shape -> flow -> Ownership_holds.visiting option -> flow =
 fun definition flow lent_items ->
  let outer_path = flow.path and outer_walk = flow.walk in
  let fact = Ownership_scopes.parameters_known definition outer_walk in
  let scope = Ownership_scopes.scope definition.base definition.locals in
  let walk = in_function (scope_entered outer_walk scope) definition.number ~result:(Ownership_facts.result_at (facts outer_walk) definition.position) in
  captures_entered walk;
  if Ownership_facts.parameters_at (facts outer_walk) definition.position <> None then add_matched walk definition.position.offset;
  (match definition.parameters.binding with
   | Plain -> List.iteri (fun number _ -> add_parameter walk (Binding.nth definition.base number)) (Ast.parameter_names definition.parameters)
   | Patterned _ -> ());
  let inside = Ownership_scopes.parameters_tracked definition fact lent_items { path = outer_path; walk } in
  let bound =
    match definition.parameters.binding with
    | Plain -> inside
    | Patterned { items; rest } ->
      (* A parameter's own default is refused before these rules run
         (KavaRules.defaults_held); its pattern's defaults are walked with
         the pattern. *)
      let flow = List.fold_left (fun flow (item : Ast.defaulted_pattern) -> pattern_declared item.pattern flow) inside items in
      (match rest with Some inner -> pattern_declared inner flow | None -> flow)
  in
  let hooks = loan_hooks outer_walk in
  let outer_function = hooks.function_entered definition.position in
  let _body : out = statements definition.statements bound in
  hooks.function_left outer_function;
  List.fold_left
    (fun (after : flow) binding ->
      match tracked outer_path binding with
      | _ when hooks.loan_of_read ~function_at:definition.position binding ->
        (* A global loan: read in place for the program's whole run, never
           spent here (Ownership_global_loans judges it). *)
        after
      | Some held when held.owner = outer_walk.function_scope ->
        (match spent_why held.name held.status with
         | Some why -> refuse definition.position (why ^ ", and the closure here would take it")
         | None -> ());
        (match held.mode with Owned | Owned_const -> add_handover outer_walk held ~at:definition.position Captured | _ -> ());
        spend after held ~line:definition.position.line
      | _ ->
        capture outer_walk binding;
        after)
    { path = outer_path; walk = outer_walk } (captures_left walk)

(* Two operands read in turn, each in its handling. *)
and operands left left_handling right right_handling flow = expression right right_handling (expression left left_handling flow)

(* A spread walked: refused when it would copy a held container's items
   that aren't values. *)
and spread_walked code (flow : flow) : flow =
  (match Ownership_holds.held code flow with
   | Some held when not (Ownership_holds.are_items_values held.shape) ->
     let name = held.root.name in
     refuse (Ownership_holds.reach_start code)
       (Printf.sprintf "`...%s` copies `%s`'s items into another value, which would share them: hand `%s` over whole, or take each item out (`%s.take(...)`)"
          name name name name)
   | _ -> ());
  expression code Lent flow

(* An expression walked, the value it gives in its handling: refused when it
   would keep what it reaches in a held variable. The left spine (a binary
   or logical chain's left operands, a member's or an index's receivers, a
   Chain's inside, a call's receiver or callee: Ownership_holds.spine_child)
   is walked by loops, so a chain as long as the program never deepens the
   stack: the spine is listed to its foot; each node's reaching is found
   from its child's, foot first, so each is found once; then each node,
   outermost first, is checked in its handling with the flow given, as the
   Roc's recursion checks it on the way down, and gives its child's
   handling and what it does after its child, as a function of the flow;
   last the foot is walked and those functions applied, innermost first. *)
and expression (code : Ast.expression) handling (flow : flow) : flow =
  let rec to_foot (code : Ast.expression) nodes_innermost_first =
    match Ownership_holds.spine_child code with Some child -> to_foot child (code :: nodes_innermost_first) | None -> (code, nodes_innermost_first)
  in
  let foot, nodes_innermost_first = to_foot code [] in
  let foot_reaching = Ownership_holds.reaching foot ~below:None flow in
  (* The ids each spine node names, the foot's at 0, found on demand from
     the nearest found below, each once (a call's `inout` check reads its
     callee's). *)
  let spine = Array.of_list (foot :: nodes_innermost_first) in
  let spine_ids = Array.make (Array.length spine) None in
  let ids_at index =
    let rec lowest_unfound below = if below > 0 && spine_ids.(below - 1) = None then lowest_unfound (below - 1) else below in
    for at = lowest_unfound index to index do
      if spine_ids.(at) = None then
        spine_ids.(at) <-
          Some
            (if at = 0 then Ownership_handlings.ids_named foot
             else Ownership_handlings.spine_node_ids spine.(at) ~child_ids:(fun () -> Option.get spine_ids.(at - 1)))
    done;
    Option.get spine_ids.(index)
  in
  let _, _, nodes_outermost_first =
    List.fold_left
      (fun (below, index, listed) node ->
        let mine = Ownership_holds.reaching node ~below:(Some below) flow in
        (mine, index + 1, (node, mine, below, index) :: listed))
      (foot_reaching, 1, []) nodes_innermost_first
  in
  let foot_handling, afters_innermost_first =
    List.fold_left
      (fun (handling, afters) (node, (mine : Ownership_holds.reaching), below, index) ->
        part_checked node mine handling;
        let child_handling, after = spine_step node handling ~below ~child_ids:(fun () -> ids_at (index - 1)) flow in
        (child_handling, after :: afters))
      (handling, []) nodes_outermost_first
  in
  part_checked foot foot_reaching foot_handling;
  List.fold_left (fun flow after -> after flow) (expression_walked foot foot_handling flow) afters_innermost_first

(* A node kept, moved or handed over: refused when it is a part of a held
   variable. *)
and part_checked (code : Ast.expression) (mine : Ownership_holds.reaching) handling =
  match handling with
  | Kept | Moved _ | Handed _ -> (
    match mine.part with
    | Some (reached, reach) -> refuse (Ownership_holds.reach_start code) (Ownership_holds.part_kept reached.root reach)
    | None -> ())
  | Lent | Lent_for_change | Test -> ()

(* One spine node above its child ([below] is the child's reaching): its
   child's handling, and what it does after its child is walked. *)
and spine_step (code : Ast.expression) handling ~(below : Ownership_holds.reaching) ~child_ids (flow : flow) : handling * (flow -> flow) =
  match code with
  | Binary { operator = Add; left; right; _ } ->
    (* A sum is never an object, so an item that isn't a value (an array, a
       record) is only read by it. *)
    let is_left_read : bool = below.part <> None in
    let is_right_read : bool = Ownership_holds.part right flow <> None in
    let left_handling = if Ownership_handlings.is_lengthening right || is_left_read then Lent else Kept in
    let right_handling = if Ownership_handlings.is_lengthening left || is_right_read then Lent else Kept in
    (left_handling, fun read -> expression right right_handling read)
  | Binary { right; _ } -> (Lent, fun read -> expression right Lent read)
  | Logical (_, _, right) ->
    let side = if handling = Test then Test else Kept in
    (side, fun read -> either read (expression right side read))
  | Member _ | Optional_member _ -> (Lent, Fun.id)
  | Index { key; _ } | Optional_index { key; _ } -> (Lent, fun read -> expression key Lent read)
  | Chain _ -> (handling, Fun.id)
  | Optional_call { callee = Member { key = "take"; position = at; _ }; _ } -> refuse at "a `take` is called with its arguments at once: write `m.take(k)`"
  | Call { callee; arguments; position; _ } | Optional_call { callee; arguments; position; _ } ->
    let receiver_handling = match callee with Member { key; _ } when Ownership_handlings.is_self_giving_method key -> Kept | _ -> Lent in
    (receiver_handling, fun called -> call callee arguments position ~receiver:below ~callee_ids:(fun () -> Ownership_handlings.callee_ids callee ~child_ids) flow called)
  | _ -> invalid_arg "Ownership_walk.spine_step: a spine's foot has no child"

(* One case for each expression form at a spine's foot: long, as a
   dispatcher is. *)
and expression_walked (code : Ast.expression) handling (flow : flow) : flow =
  match code with
  | Name (name, slot, at) ->
    (* `o.k = own v` and `let t = own v` hand `v` over. *)
    let handling = match handling with Moved into when argument_hold flow.walk at = Owned -> Handed into | _ -> handling in
    name_used ~name ~slot ~at ~handling flow
  | Template (texts, parts, _) ->
    let part_handling = if List.exists (fun text -> text <> "") texts then Lent else Kept in
    List.fold_left (fun flow part -> expression part part_handling flow) flow parts
  | Array_lit (items, _) -> elements items (Moved Stored) flow
  | Object_lit (parts, _) ->
    List.fold_left
      (fun flow (part : Ast.object_part) ->
        match part with
        | Field { key = "take"; value = Function definition } ->
          refuse definition.position "`take` is kava's: it moves an item out of a Map or an Array, so a method can't be named `take`: name it otherwise"
        | Field property -> expression property.value (Moved Stored) flow
        | Object_spread (spread, _) -> spread_walked spread flow)
      flow parts
  | Unary { operand; _ } -> expression operand Lent flow
  | Conditional (test, yes, no) ->
    let tested = expression test Test flow in
    let consequent_flow = expression yes handling tested in
    let alternate_flow = expression no handling tested in
    either consequent_flow alternate_flow
  | Assign { target; operator; value; position; _ } -> assignment target operator value position flow
  | Update { target; position = updated_at; _ } -> (
    match target with
    | To_name (name, slot, at) -> name_assigned ~name ~slot ~at (name_used ~name ~slot ~at ~handling:Lent flow)
    | To_member (receiver, _) ->
      Ownership_holds.change_met ~receiver ~change:"this update" ~at:updated_at flow;
      expression receiver Lent flow
    | To_index { receiver; key; _ } ->
      Ownership_holds.change_met ~receiver ~change:"this update" ~at:updated_at flow;
      operands receiver Lent key Lent flow)
  | Function definition -> function_made definition flow None
  | Destructure (pattern, given, _) -> pattern_assigned pattern (expression given (Moved (pattern_into pattern)) flow)
  | New (callee, arguments, _) -> elements arguments Kept (expression callee Lent flow)
  | Instance (_, methods) -> expression methods (Moved Stored) flow
  | Instance_of (given, class_expression, _, _) -> operands given Lent class_expression Lent flow
  | Number _ | Text _ | Boolean _ | Null | Undefined -> flow
  | Binary _ | Logical _ | Member _ | Optional_member _ | Index _ | Optional_index _ | Chain _ | Call _ | Optional_call _ ->
    invalid_arg "Ownership_walk.expression_walked: a spine's node is walked by expression's loop"

and elements items handling flow =
  List.fold_left
    (fun flow (item : Ast.element) -> match item with Single tree -> expression tree handling flow | Spread (tree, _) -> spread_walked tree flow)
    flow items

(* An owned append (`s = s + piece`, or `s += piece`): the name read as a
   lend at [appended_at], the piece lent, the name given its new value, and
   the append recorded. *)
and owned_append ~name ~slot ~name_at ~appended_at ~piece ~append flow =
  let read = name_used ~name ~slot ~at:appended_at ~handling:Lent flow in
  let pieced = expression piece Lent read in
  with_append (name_assigned ~name ~slot ~at:name_at pieced) append

and assignment (target : Ast.target) (operator : Ast.assignment_operator) given (at : Lexer.source_position) (flow : flow) : flow =
  let given_handling = match operator with Combine _ -> Lent | Set | Logically _ -> Moved Stored in
  (match operator with Combine _ -> () | Set | Logically _ -> stored target given at flow);
  match target with
  | To_name (name, slot, name_at) -> (
    let owned = owned_variable slot flow in
    let is_self appended : bool = match owned with Some binding -> Ownership_handlings.names_variable appended binding | None -> false in
    match (operator, (given : Ast.expression)) with
    | Set, Binary { operator = Add; left = Name (_, _, appended_at) as appended; right = piece; position = operator_at; _ } when is_self appended ->
      owned_append ~name ~slot ~name_at ~appended_at ~piece ~append:{ name = appended_at; operator = operator_at } flow
    | Combine Add, _ when owned <> None ->
      owned_append ~name ~slot ~name_at ~appended_at:name_at ~piece:given ~append:{ name = name_at; operator = at } flow
    (* Rule 8: an owned array given its own filter (a copy of some of its
       items) back keeps what it owned, so the receiver is only read. *)
    | Set, Call { callee = Member { receiver = Name (_, receiver_slot, _); key; _ }; _ }
      when Ownership_fresh.is_keeping_method key && owned <> None && variable receiver_slot = owned ->
      name_assigned ~name ~slot ~at:name_at (expression given Lent flow)
    | Set, _ -> name_assigned ~name ~slot ~at:name_at (expression given (Moved (Bound (variable slot))) flow)
    | Combine _, _ ->
      let read = name_used ~name ~slot ~at:name_at ~handling:Lent flow in
      name_assigned ~name ~slot ~at:name_at (expression given Lent read)
    | Logically _, _ ->
      let read = name_used ~name ~slot ~at:name_at ~handling:Test flow in
      let assigned = name_assigned ~name ~slot ~at:name_at (expression given (Moved (Bound (variable slot))) read) in
      either read assigned)
  | To_member (receiver, _) ->
    Ownership_holds.change_met ~receiver ~change:"this assignment" ~at flow;
    expression given given_handling (expression receiver Lent flow)
  | To_index { receiver; key; _ } ->
    Ownership_holds.change_met ~receiver ~change:"this assignment" ~at flow;
    expression given given_handling (operands receiver Lent key Lent flow)

(* T2 and T3: a value given to an owned variable, or stored into a held
   value at any depth, is new. *)
and stored (target : Ast.target) given at (flow : flow) =
  let into_held receiver reach =
    let reached =
      match Ownership_holds.held receiver flow with
      | Some held -> Some held
      | None -> Option.map fst (Ownership_holds.part receiver flow)
    in
    match reached with
    | Some reached ->
      Ownership_fresh.transfer ~into:("`" ^ reached.root.name ^ "`") given (Ownership_holds.reached_shape reached.shape reach) ~at flow
    | None -> Ownership_fresh.put_unheld ~receiver given ~at flow
  in
  match target with
  | To_name (name, slot, _) -> (
    match owned_variable slot flow with
    | Some binding -> (
      match tracked flow.path binding with
      | Some held -> Ownership_fresh.transfer ~given_back:binding ~into:("`" ^ name ^ "`") given held.shape ~at flow
      | None -> ())
    | None -> (
      (* Q8: a plain variable given an `): own` result. A plain parameter is
         left alone: `own let` can't be written on it, and the backend's own
         frees release what it is given (docs/LANGUAGE.md, Q8's row). *)
      match variable slot with
      | Some binding when not (is_parameter flow.walk binding) ->
        Ownership_fresh.plain_bound ~name ~fix:(Printf.sprintf "declare it `own let %s`" name) given ~at flow
      | _ -> ()))
  | To_member (receiver, key) -> into_held receiver (Field key)
  | To_index { receiver; _ } -> into_held receiver Item

(* T3 by a method: each argument `push` and `unshift` put into a held
   array, `splice`'s inserted items, a Set's `add`, and a Map's `set`'s
   value; `fill` puts its one value in every item, so only a scalar. *)
and method_stored (callee : Ast.expression) ~(receiver : Ownership_holds.reaching) arguments at (flow : flow) =
  match callee with
  | Member { key = ("push" | "unshift" | "fill" | "splice" | "set" | "add") as method_name; _ } -> (
    let reached = match receiver.held with Some held -> Some held | None -> Option.map fst receiver.part in
    match reached with
    | Some reached -> (
      let into = "`" ^ reached.root.name ^ "`" in
      let shape : Kava_types.shape option option =
        match (reached.shape, method_name) with
        | Some (Map_of (_, value)), "set" -> Some (Some value)
        | Some (Set_of item), "add" -> Some (Some item)
        | Some (Array_of item), ("push" | "unshift" | "fill" | "splice") -> Some (Some item)
        | None, _ -> Some None
        | Some _, _ -> None
      in
      match shape with
      | None -> ()
      | Some shape ->
        let is_stored number : bool =
          match method_name with "set" -> number = 1 | "splice" -> number >= 2 | "fill" | "add" -> number = 0 | _ -> true
        in
        if method_name = "fill" && not (Ownership_holds.is_value shape) then
          refuse at
            (Refusal_kinds.said Wrong
               (Printf.sprintf "`fill` puts one value in every item of %s, so its items would share it: push a new value for each item instead" into))
        else
          List.iteri
            (fun number (argument : Ast.element) ->
              if is_stored number then
                match argument with
                | Single tree -> Ownership_fresh.transfer ~into tree shape ~at flow
                | Spread (tree, spread_at) ->
                  Ownership_fresh.transfer ~into (Array_lit ([ Spread (tree, spread_at) ], spread_at)) (Option.map (fun item -> Kava_types.Array_of item) shape) ~at flow)
            arguments)
    | None -> (
      (* Q8 extended: an `): own` result put in what no owner holds. *)
      match callee with
      | Member { receiver = put_in; key; _ } when key <> "fill" ->
        List.iteri
          (fun number (argument : Ast.element) ->
            let is_stored : bool = match key with "set" -> number = 1 | "splice" -> number >= 2 | "add" -> number = 0 | _ -> true in
            match argument with Single tree when is_stored -> Ownership_fresh.put_unheld ~receiver:put_in tree ~at flow | _ -> ())
          arguments
      | _ -> ()))
  | _ -> ()

(* A call after its callee is read ([called]; [receiver] is the reaching
   of the spine child the callee was walked by, [flow] the expression's
   entry): each argument in the handling its hold and the callee's
   parameter give it. *)
and call (callee : Ast.expression) arguments (call_at : Lexer.source_position) ~(receiver : Ownership_holds.reaching) ~callee_ids (flow : flow) (called : flow) : flow =
  let is_log : bool = Ownership_handlings.is_console_log callee in
  Ownership_holds.method_change_met callee ~receiver called;
  Ownership_holds.take_met ~callee ~call_at called;
  let visiting = Ownership_holds.visiting ~callee ~receiver ~count:(List.length arguments) in
  let names = lazy (Ownership_handlings.call_names ~callee_ids:(callee_ids ()) ~arguments) in
  Ownership_loans.loan_met ~callee ~arguments called;
  method_stored callee ~receiver arguments call_at called;
  let declared = match callee with Name (_, slot, _) -> Option.bind (variable slot) (Ownership_paths.callee called.walk) | _ -> None in
  let _, walked =
    List.fold_left
      (fun (number, (walked : flow)) (argument : Ast.element) ->
        let walked =
          match (argument, visiting) with
          | Spread (tree, _), _ when is_log -> expression tree Lent walked
          | Spread (tree, spread_at), _ -> (
            (* A spread gives its items bare: no hold, so a parameter at or
               after it that holds one (`own`, `lent`, `inout`) can't be
               given it (q256). *)
            let held_after =
              match declared with
              | Some found -> Option.map (fun held -> (found.name, held)) (List.find_opt (fun (held : Ownership_facts.parameter_hold) -> held.hold <> Shared) (List.filteri (fun i _ -> i >= number) found.holds))
              | None -> None
            in
            match held_after with
            | Some (callee_name, held) ->
              let word = match held.hold with Owned -> "own" | Lent -> "lent" | In_out -> "inout" | Shared -> "" in
              let who, fix =
                match Class_desugaring.constructed_class callee_name with
                | Some class_name ->
                  ("`" ^ class_name ^ "`'s constructor", "write the constructor out, each of its parameters a name (no pattern), and a derived class's own constructor handing each to `super(...)`")
                | None -> ("`" ^ callee_name ^ "`", "pass each argument by name")
              in
              refuse spread_at (Printf.sprintf "%s holds its parameter `%s` (`%s`), which a spread can't give: %s" who held.name word fix)
            | None -> spread_walked tree walked)
          | Single (Function definition), Some items when number = 0 -> function_made definition walked (Some items)
          | Single tree, Some items when number = 0 ->
            let method_name = match callee with Member { key; _ } -> key | _ -> "the method" in
            let container = items.container.name in
            let at =
              match Ownership_holds.first_place tree with
              | Some place -> place
              | None -> ( match Ownership_holds.first_place callee with Some place -> place | None -> call_at)
            in
            refuse at
              (Printf.sprintf "`%s.%s`'s callback must be written in place, so its use of each item can be held: write `%s.%s((item) => ...)`" container
                 method_name container method_name)
          | Single tree, _ -> (
            let place = Ownership_holds.first_place tree in
            let parameter = Ownership_handlings.parameter ~callee ~number flow in
            (* A desugared name given whole (a class's maker forwarding its
               parameters, and `this`, to its constructor) writes no hold: it
               forwards the one its callee's parameter asks. Only a name
               itself: a desugared receiver (`super.m`'s `this`) is no
               forwarding. *)
            let hold : Kava_types.hold =
              match (tree, parameter, place) with
              | Name (_, _, { origin = Desugared; _ }), Some held, _ -> held.hold
              | _, _, Some at -> argument_hold flow.walk at
              | _, _, None -> Shared
            in
            (* A refusal names a callee the program declares, which has a place. *)
            let refused why =
              let refused_at =
                match place with
                | Some at -> at
                | None -> (
                  match Ownership_holds.first_place callee with
                  | Some at -> at
                  | None -> invalid_arg "Ownership_walk.call: a refused call's callee is a name")
              in
              refuse refused_at why
            in
            let handling =
              let into : Ownership_facts.into =
                match callee with
                | _ when is_log -> Printed
                | Member _ | Optional_member _ -> Stored
                | Name (_, slot, _) -> Own_argument { callee = variable slot; number }
                | _ -> Own_argument { callee = None; number }
              in
              match Ownership_handlings.argument_handling ~tree ~hold ~parameter ~is_log ~into with Ok found -> found | Error why -> refused why
            in
            (match (hold, tree) with
             | In_out, Name (written, slot, _) -> (
               match variable slot with
               | Some binding when Ownership_handlings.is_lent_twice (Lazy.force names) ~number binding ->
                 refused (Printf.sprintf "`%s` is lent for change in this call, and used in it again" written)
               | _ -> ())
             | _ -> ());
            (* A2: an argument lent for change or handed over excludes every
               other argument with its root, a loop's or a callback's item
               counted by its array. *)
            (match (hold, tree) with
             | (In_out | Owned), Name (written, slot, _) -> (
               match variable slot with
               | Some lent ->
                 let lent_chain = Ownership_handlings.item_chain lent walked in
                 let how = if hold = In_out then "lends for change (`inout " ^ written ^ "`)" else "hands over (`own " ^ written ^ "`)" in
                 List.iteri
                   (fun other (element : Ast.element) ->
                     if other <> number then
                       let code = match element with Single code | Spread (code, _) -> code in
                       match Ownership_handlings.root_shared code ~lent ~lent_chain walked with
                       | Some shared ->
                         refused
                           (Refusal_kinds.said Wrong
                              (Printf.sprintf
                                 "`%s` is an item of `%s`, and this call %s: pass `inout %s` and the index, and reach the item inside by a loop that counts to it"
                                 shared.item shared.container how shared.container))
                       | None -> ())
                   arguments
               | None -> ())
             | _ -> ());
            (* T5: an argument to an `own` parameter, or lent to one whose
               type holds a part that can change, is new. *)
            (match (parameter, declared) with
             | Some ({ hold = (Owned | Lent | In_out) as held_by; _ } as taking), Some known ->
               let shape = Option.join (List.nth_opt known.shapes number) in
               if held_by = Owned || Ownership_fresh.is_deep shape then
                 let into = Printf.sprintf "`%s`'s parameter `%s`" taking.callee taking.name in
                 let lending = match held_by with Lent -> Some "lent" | In_out -> Some "inout" | _ -> None in
                 Ownership_fresh.transfer ?lending ~into tree shape ~at:(Option.value place ~default:call_at) walked
             | _ -> ());
            expression tree handling walked)
        in
        (number + 1, walked))
      (0, called) arguments
  in
  walked
