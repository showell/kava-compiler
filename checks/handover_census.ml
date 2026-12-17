(* The handover census's rules (checks/compare_found.ml prints its line):
   U3's proved holds and owned handovers (Middle.Ownership_facts' held and
   handovers) held to sources the code that records them doesn't use.

   - Holds, against the resolver: each `own let` or `own const` the reader
     read is the variable its declared name resolves to (the tree's slot at
     that name), and each parameter written `own`, `lent` or `inout` is the
     variable Resolve gives its name in its function's scope (the first of
     the function's locals so named, Resolve.frame's rule), the parameters
     the program wrote taken in order, past any the class desugaring added
     (their places are Desugared). The proved holds are exactly those, each
     with its mode.
   - Spends: each spend the walk made of an owned variable (its own record,
     Ownership.found_with_spends) is some handover's, by variable and line,
     and each handover is some spend's.
   - Destinations, against the tree: a handover at a name takes the
     destination the name's place in the tree gives a value written there
     ([destinations], a walk of its own, by syntax alone); one at a
     function's place is Captured.

   Each rule broken is a difference, named. *)

open Middle

(* A destination as the tree gives it, Bound's binding kept when the name
   has one. *)
type destination = Returned | Thrown | Bound of Binding.t option | Unpacked | Stored | Own_argument | Printed

let destination_of_into (into : Ownership_facts.into) =
  match into with
  | Returned -> Some Returned
  | Thrown -> Some Thrown
  | Bound b -> Some (Bound b)
  | Unpacked -> Some Unpacked
  | Stored -> Some Stored
  | Own_argument _ -> Some Own_argument
  | Printed -> Some Printed
  | Captured -> None

let destination_text = function
  | Returned -> "Returned"
  | Thrown -> "Thrown"
  | Bound (Some b) -> Printf.sprintf "Bound #%d" (Binding.to_int b)
  | Bound None -> "Bound none"
  | Unpacked -> "Unpacked"
  | Stored -> "Stored"
  | Own_argument -> "Own_argument"
  | Printed -> "Printed"

let variable (slot : Ast.slot) = match slot with Local { binding; _ } -> Some binding | _ -> None

(* What the census reads off the tree: each name's destination by its
   place's offset, each declared name's variable by its offset, the
   functions' places, and each written function's parameters' variables
   (by its place's offset), as Resolve binds them. *)
type tree_facts = {
  destinations : (int, destination) Hashtbl.t;
  declared : (int, Binding.t) Hashtbl.t;
  functions : (int, unit) Hashtbl.t;
  parameters : (int, Binding.t option list) Hashtbl.t;
}

let is_console_log (callee : Ast.expression) : bool =
  match callee with Member { receiver = Name ("console", Global _, _); key = "log"; _ } -> true | _ -> false

let pattern_destination (pattern : Ast.pattern) = match pattern with Leaf (To_name (_, slot, _)) -> Bound (variable slot) | _ -> Unpacked

(* The first index of [name] in [names]: Resolve.frame's rule. *)
let first_index name names =
  let rec go i = function [] -> None | n :: rest -> if n = name then Some i else go (i + 1) rest in
  go 0 names

let tree_facts (program : Ast.program) : tree_facts =
  let facts = { destinations = Hashtbl.create 64; declared = Hashtbl.create 16; functions = Hashtbl.create 16; parameters = Hashtbl.create 16 } in
  (* A worklist of expressions with the destination of their value, and of
     statements, so a long chain never deepens the stack. *)
  let expressions = Stack.create () and statements = Stack.create () in
  let expression ?into e = Stack.push (e, into) expressions in
  let statement s = Stack.push s statements in
  (* An expression whose value goes nowhere a handover could. *)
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
    Option.iter (fun e -> expression ~into:(pattern_destination d.pattern) e) d.default
  in
  let func : 'name. 'name Ast.function_shape -> unit =
   fun definition ->
    Hashtbl.replace facts.functions definition.position.offset ();
    (match definition.position.origin with
     | Written ->
       (* Each written parameter's variable: a name's, Resolve's first
          local so named; an item's, its leaf's slot; none for a pattern. *)
       let bindings =
         match definition.parameters.binding with
         | Plain ->
           List.filter_map
             (fun (p : Ast.parameter_name) ->
               if p.position.origin <> Written then None
               else Some (Option.map (fun i -> Binding.nth definition.base i) (first_index p.name definition.locals)))
             definition.parameters.names
         | Patterned { items; rest } ->
           List.filter_map
             (fun (pattern : Ast.pattern) ->
               match pattern with
               | Leaf (To_name (_, _, at)) when at.origin <> Written -> None
               | Leaf (To_name (_, slot, _)) -> Some (variable slot)
               | _ -> Some None)
             (Long_lists.append (Long_lists.map (fun (d : Ast.defaulted_pattern) -> d.pattern) items) (Option.to_list rest))
       in
       Hashtbl.replace facts.parameters definition.position.offset bindings
     | Desugared -> ());
    (match definition.parameters.binding with
     | Plain -> ()
     | Patterned { items; rest } -> List.iter defaulted items; Option.iter pattern rest);
    List.iter statement definition.statements
  in
  let arguments ?into items =
    List.iter (fun (item : Ast.element) -> match item with Single e -> expression ?into e | Spread (e, _) -> expression e) items
  in
  let block (b : Ast.block) = List.iter statement b.statements in
  statement (Block_statement program);
  while not (Stack.is_empty expressions && Stack.is_empty statements) do
    if not (Stack.is_empty statements) then begin
      match Stack.pop statements with
      | Ast.Expression e -> expression e
      | Declare (_, declarators) ->
        List.iter
          (fun (d : Ast.declarator) ->
            pattern d.pattern;
            Option.iter (fun e -> expression ~into:(pattern_destination d.pattern) e) d.init)
          declarators
      | Function_declaration { definition; _ } -> func definition
      | If (test, yes, no) -> expression test; statement yes; statement no
      | While loop -> expression loop.test; statement loop.body
      | For loop ->
        statement loop.init;
        Option.iter read loop.test;
        Option.iter read loop.update;
        statement loop.body
      | For_of loop -> pattern loop.pattern; expression loop.iterable; statement loop.body
      | Block_statement b -> block b
      | Return e -> expression ~into:Returned e
      | Throw (e, _) -> expression ~into:Thrown e
      | Try t ->
        block t.block;
        Option.iter (fun (c : Ast.catch_clause) -> Option.iter (fun (p, _) -> pattern p) c.bound; block c.body) t.handler;
        Option.iter block t.finalizer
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
      | Assign { target; operator; value; _ } ->
        let into : destination option =
          match (operator, target) with
          | Combine _, _ -> None
          | (Set | Logically _), To_name (_, slot, _) -> Some (Bound (variable slot))
          | (Set | Logically _), (To_member _ | To_index _) -> Some Stored
        in
        pattern (Leaf target);
        expression ?into value
      | Destructure (p, given, _) -> pattern p; expression ~into:(pattern_destination p) given
      | Call { callee; arguments = items; _ } | Optional_call { callee; arguments = items; _ } ->
        let into =
          if is_console_log callee then Printed
          else match callee with Member _ | Optional_member _ -> Stored | _ -> Own_argument
        in
        expression callee;
        arguments ~into items
      | New (callee, items, _) -> expression callee; arguments items
      | Instance (_, methods) -> expression ~into:Stored methods
      | Function definition -> func definition
      | Template (_, parts, _) -> List.iter read parts
      | Unary { operand; _ } -> expression operand
      | Binary { left; right; _ } -> expression left; expression right
      | Update { target; _ } -> pattern (Leaf target)
      | Member { receiver; _ } | Optional_member { receiver; _ } -> expression receiver
      | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> expression receiver; expression key
      | Instance_of (given, class_expression, _, _) -> expression given; expression class_expression
      | Number _ | Text _ | Boolean _ | Null | Undefined -> ()
    end
  done;
  facts

let mode_text (m : Ownership_facts.held_mode) = match m with Owned -> "Owned" | Owned_const -> "Owned_const" | In_out -> "In_out" | Lent -> "Lent"

(* The census's differences for one found program: each a sentence. *)
let differences ~(reader : Reader_facts.t) ~(tree : Ast.program) ~(found : Ownership_facts.found) ~(spends : (Binding.t * int) list) =
  let facts = tree_facts tree in
  let out = ref [] in
  let differ why = out := why :: !out in
  (* Holds, against the resolver. *)
  let expected = Hashtbl.create 16 in
  let expect binding mode = Hashtbl.replace expected (Binding.to_int binding) mode in
  List.iter
    (fun (d : Reader_facts.owned_declaration) ->
      match Hashtbl.find_opt facts.declared d.name_offset with
      | Some b -> expect b (if d.is_fixed then "Owned_const" else "Owned")
      | None -> differ (Printf.sprintf "the `own` declaration at byte %d names no variable in the tree" d.name_offset))
    reader.owned_declared;
  List.iter
    (fun (held : Reader_facts.parameter_holds) ->
      match Hashtbl.find_opt facts.parameters held.function_offset with
      | None -> differ (Printf.sprintf "the parameters' holds at byte %d match no written function" held.function_offset)
      | Some bindings ->
        let rec pair holds bindings =
          match (holds, bindings) with
          | (h : Reader_facts.parameter_hold) :: holds, b :: bindings ->
            (match (b, h.hold) with
             | None, _ | _, Shared -> ()
             | Some b, Owned -> expect b "Owned"
             | Some b, Lent -> expect b "Lent"
             | Some b, In_out -> expect b "In_out");
            pair holds bindings
          | _ -> ()
        in
        pair held.holds bindings)
    reader.parameter_holds;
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
  (* Spends and handovers, each the other's. *)
  let key binding line = (Binding.to_int binding, line) in
  let spent = Hashtbl.create 16 and handed = Hashtbl.create 16 in
  List.iter (fun (b, line) -> Hashtbl.replace spent (key b line) ()) spends;
  List.iter (fun (h : Ownership_facts.handover) -> Hashtbl.replace handed (key h.binding h.at.line) h.name) found.handovers;
  Hashtbl.iter (fun (id, line) () -> if not (Hashtbl.mem handed (id, line)) then differ (Printf.sprintf "#%d is spent at line %d with no handover" id line)) spent;
  Hashtbl.iter
    (fun (id, line) name -> if not (Hashtbl.mem spent (id, line)) then differ (Printf.sprintf "`%s` (#%d) is handed over at line %d with no spend" name id line))
    handed;
  (* Destinations, against the tree. *)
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
