open Middle

type destination = Returned | Bound of Binding.t option | Unpacked | Stored | Own_argument | Printed

let destination_of_into (into : Ownership_facts.into) =
  match into with
  | Returned -> Some Returned
  | Bound b -> Some (Bound b)
  | Unpacked -> Some Unpacked
  | Stored -> Some Stored
  | Own_argument _ -> Some Own_argument
  | Printed -> Some Printed
  | Captured -> None

let destination_text = function
  | Returned -> "Returned"
  | Bound (Some b) -> Printf.sprintf "Bound #%d" (Binding.to_int b)
  | Bound None -> "Bound none"
  | Unpacked -> "Unpacked"
  | Stored -> "Stored"
  | Own_argument -> "Own_argument"
  | Printed -> "Printed"

let variable (slot : Ast.slot) = match slot with Local { binding; _ } -> Some binding | _ -> None

type tree_facts = {
  destinations : (int, destination) Hashtbl.t;
  declared : (int, Binding.t) Hashtbl.t;
  functions : (int, unit) Hashtbl.t;
  parameters : (int, Binding.t option list) Hashtbl.t;
  holds : (int, Tree_types.parameter_hold list) Hashtbl.t;
}

let pattern_destination (pattern : Ast.pattern) = match pattern with Leaf (To_name (_, slot, _)) -> Bound (variable slot) | _ -> Unpacked

let first_index name names =
  let rec go i = function [] -> None | n :: rest -> if n = name then Some i else go (i + 1) rest in
  go 0 names

let tree_facts (program : Ast.program) : tree_facts =
  let facts = { destinations = Hashtbl.create 64; declared = Hashtbl.create 16; functions = Hashtbl.create 16; parameters = Hashtbl.create 16; holds = Hashtbl.create 16 } in
  let expressions = Stack.create () and statements = Stack.create () in
  let expression ?into e = Stack.push (e, into) expressions in
  let statement s = Stack.push s statements in
  let read e = expression e in
  let rec pattern (p : Ast.pattern) =
    match p with
    | Leaf (To_name (_, slot, at)) -> (match variable slot with Some b -> Hashtbl.replace facts.declared at.offset b | None -> ())
    | Leaf (To_member (receiver, _)) -> expression receiver
    | Leaf (To_index { receiver; key; _ }) -> expression receiver; expression key
    | Array_pattern (items, rest) ->
      List.iter (fun (item : Ast.array_item) -> match item with Item d -> defaulted d | Hole -> ()) items;
      Option.iter pattern rest
    | Object_pattern (properties, rest) ->
      List.iter (fun (property : Ast.property_pattern) -> defaulted property.value) properties;
      Option.iter pattern rest
  and defaulted (d : Ast.defaulted_pattern) =
    pattern d.pattern;
    Option.iter (fun e -> expression ~into:(pattern_destination d.pattern) (Ast.value_expression e)) d.default
  in
  let func : 'name. 'name Ast.function_shape -> unit =
   fun definition ->
    Hashtbl.replace facts.functions definition.position.offset ();
    (match definition.position.origin with
     | Written ->
       let bindings =
         match Ast.parameter_binding definition.parameters with
         | Plain ->
           List.filter_map
             (fun (p : Ast.parameter_name) ->
               if p.position.origin <> Written then None
               else Some (Option.map (fun i -> Binding.nth definition.base i) (first_index p.name definition.locals)))
             (Ast.parameter_bindings definition.parameters)
         | Patterned { items; rest } ->
           List.filter_map
             (fun (pattern : Ast.pattern) ->
               match pattern with
               | Leaf (To_name (_, _, at)) when at.origin <> Written -> None
               | Leaf (To_name (_, slot, _)) -> Some (variable slot)
               | _ -> Some None)
             (Long_lists.append (Long_lists.map (fun (d : Ast.defaulted_pattern) -> d.pattern) items) (Option.to_list rest))
       in
       Hashtbl.replace facts.parameters definition.position.offset bindings;
       Hashtbl.replace facts.holds definition.position.offset (Tree_types.parameter_holds definition.parameters)
     | Desugared -> ());
    (match Ast.parameter_binding definition.parameters with
     | Plain -> ()
     | Patterned { items; rest } -> List.iter defaulted items; Option.iter pattern rest);
    List.iter statement definition.statements
  in
  let arguments ?into items =
    List.iter (fun (item : Ast.element) -> match item with Single e -> expression ?into e | Spread (e, _) -> expression e) items
  in
  let block (b : Ast.block) = List.iter statement b.statements in
  let written (w : Ast.write) =
    match w with
    | Assign { target; operator; value = (Plain_value value | Handed_value value); _ } ->
      let into : destination option =
        match (operator, target) with
        | Combine _, _ -> None
        | (Set | Logically _), To_name (_, slot, _) -> Some (Bound (variable slot))
        | (Set | Logically _), (To_member _ | To_index _) -> Some Stored
      in
      pattern (Leaf target);
      expression ?into value
    | Destructure (p, (Plain_value given | Handed_value given), _) -> pattern p; expression ~into:(pattern_destination p) given
    | Update { target; _ } -> pattern (Leaf target)
  in
  statement (Block_statement program);
  while not (Stack.is_empty expressions && Stack.is_empty statements) do
    if not (Stack.is_empty statements) then begin
      match Stack.pop statements with
      | Ast.Expression e -> expression e
      | Effect w -> written w
      | Declare_owned owned -> statement (Ast.declared_view owned)
      | Declare (_, declarators) ->
        List.iter
          (fun (d : Ast.declarator) ->
            pattern d.pattern;
            Option.iter (fun e -> expression ~into:(pattern_destination d.pattern) (Ast.value_expression e)) d.init)
          declarators
      | Function_declaration { definition; _ } -> func definition
      | If (test, yes, no) -> expression test; statement yes; statement no
      | While loop -> expression loop.test; statement loop.body
      | For loop ->
        statement loop.init;
        Option.iter read loop.test;
        Option.iter (fun (u : Ast.loop_update) -> match u with Stepped_by w -> written w | Evaluated e -> read e) loop.update;
        statement loop.body
      | For_of loop -> pattern loop.pattern; expression loop.iterable; statement loop.body
      | Block_statement b -> block b
      | Return e -> expression ~into:Returned e
      | Switch s ->
        expression s.discriminant;
        List.iter (fun (c : Ast.case) -> Option.iter read c.test; List.iter statement c.statements) s.cases
      | Labelled (_, s) -> statement s
      | Break _ | Continue _ | Empty -> ()
    end
    else begin
      let e, into = Stack.pop expressions in
      match (e : Ast.expression) with
      | Name (_, _, at) -> Option.iter (fun d -> Hashtbl.replace facts.destinations at.offset d) into
      | Conditional (test, yes, no) -> expression test; expression ?into yes; expression ?into no
      | Chain inner -> expression ?into inner
      | Logical (_, left, right) -> expression left; expression right
      | Array_lit (items, _) -> arguments ~into:Stored items
      | Object_lit (parts, _) ->
        List.iter
          (fun (part : Ast.object_part) -> match part with Field p -> expression ~into:Stored p.value | Object_spread (s, _) -> expression s)
          parts
      | Call { callee; arguments = items; _ } | Optional_call { callee; arguments = items; _ } ->
        let into =
          if Ast.is_print_line callee then Printed
          else match callee with Member _ | Optional_member _ -> Stored | _ -> Own_argument
        in
        expression callee;
        arguments ~into (Ast.argument_elements items)
      | Function definition -> func definition
      | Template (_, parts, _) -> List.iter read parts
      | Unary { operand; _ } -> expression operand
      | Binary { left; right; _ } -> expression left; expression right
      | Member { receiver; _ } | Optional_member { receiver; _ } -> expression receiver
      | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> expression receiver; expression key
      | Number _ | Text _ | Boolean _ | Null | Undefined -> ()
      | Written _ -> .
    end
  done;
  facts

let mode_text (m : Ownership_facts.held_mode) = match m with Owned -> "Owned" | Owned_const -> "Owned_const" | In_out -> "In_out" | Lent -> "Lent"

let owned_statements (tree : Ast.program) : Ast.statement list =
  let found = ref [] in
  Tree_nodes.iter (fun node -> match node with Tree_nodes.A_statement (Declare_owned _ as s) -> found := s :: !found | _ -> ()) tree.statements;
  List.rev !found

let differences ~(tree : Ast.program) ~(found : Ownership_facts.found) ~(spends : (Binding.t * int) list) =
  let facts = tree_facts tree in
  let out = ref [] in
  let differ why = out := why :: !out in
  let expected = Hashtbl.create 16 in
  let expect binding mode = Hashtbl.replace expected (Binding.to_int binding) mode in
  List.iter
    (fun (s : Ast.statement) ->
      match s with
      | Declare_owned d -> (
        match Hashtbl.find_opt facts.declared d.position.offset with
        | Some b -> expect b (if d.binding = Const then "Owned_const" else "Owned")
        | None -> differ (Printf.sprintf "the `own` declaration at byte %d names no variable in the tree" d.position.offset))
      | _ -> ())
    (owned_statements tree);
  Hashtbl.iter
    (fun function_offset (holds : Tree_types.parameter_hold list) ->
      match Hashtbl.find_opt facts.parameters function_offset with
      | None -> ()
      | Some bindings ->
        let rec pair holds bindings =
          match (holds, bindings) with
          | (h : Tree_types.parameter_hold) :: holds, b :: bindings ->
            (match (b, h.hold) with
             | None, _ | _, Shared -> ()
             | Some b, Owned -> expect b "Owned"
             | Some b, Lent -> expect b "Lent"
             | Some b, In_out -> expect b "In_out");
            pair holds bindings
          | _ -> ()
        in
        pair holds bindings)
    facts.holds;
  let proved = Hashtbl.create 16 in
  List.iter (fun (h : Ownership_facts.held) -> Hashtbl.replace proved (Binding.to_int h.binding) (h.name, mode_text h.mode)) found.held;
  Hashtbl.iter
    (fun id mode ->
      match Hashtbl.find_opt proved id with
      | Some (_, got) when got = mode -> ()
      | Some (name, got) -> differ (Printf.sprintf "`%s` (#%d) is proved %s, and the resolver's variable is written %s" name id got mode)
      | None -> differ (Printf.sprintf "the resolver's variable #%d is written %s, and no hold of it was proved" id mode))
    expected;
  Hashtbl.iter
    (fun id (name, got) -> if not (Hashtbl.mem expected id) then differ (Printf.sprintf "`%s` is proved %s on #%d, which no written hold resolves to" name got id))
    proved;
  let key binding line = (Binding.to_int binding, line) in
  let spent = Hashtbl.create 16 and handed = Hashtbl.create 16 in
  List.iter (fun (b, line) -> Hashtbl.replace spent (key b line) ()) spends;
  List.iter (fun (h : Ownership_facts.handover) -> Hashtbl.replace handed (key h.binding h.at.line) h.name) found.handovers;
  Hashtbl.iter (fun (id, line) () -> if not (Hashtbl.mem handed (id, line)) then differ (Printf.sprintf "#%d is spent at line %d with no handover" id line)) spent;
  Hashtbl.iter
    (fun (id, line) name -> if not (Hashtbl.mem spent (id, line)) then differ (Printf.sprintf "`%s` (#%d) is handed over at line %d with no spend" name id line))
    handed;
  List.iter
    (fun (h : Ownership_facts.handover) ->
      let place = Printf.sprintf "`%s` at %d:%d" h.name h.at.line h.at.column in
      match (destination_of_into h.into, Hashtbl.find_opt facts.destinations h.at.offset) with
      | None, _ -> if not (Hashtbl.mem facts.functions h.at.offset) then differ (place ^ " is Captured, and no function is written there")
      | Some got, Some want when got = want -> ()
      | Some got, Some want -> differ (Printf.sprintf "%s goes %s, and the tree gives %s" place (destination_text got) (destination_text want))
      | Some got, None -> differ (Printf.sprintf "%s goes %s, and the tree gives a value there no destination" place (destination_text got)))
    found.handovers;
  List.rev !out
