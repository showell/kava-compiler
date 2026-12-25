open Ast

module Bindings = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

type range = { low : int; high : int }

let safe = 9007199254740991

let literal_range (e : expression) =
  match e with
  | Number (f, _, _) when Float.is_integer f && Float.abs f <= Float.of_int safe ->
      let n = Float.to_int f in
      Some { low = n; high = n }
  | _ -> None

let hull a b = { low = min a.low b.low; high = max a.high b.high }

let type_range (integer_type : Kava_integers.integer_type) =
  match integer_type with I32 -> { low = -2147483648; high = 2147483647 } | I64 -> { low = -safe; high = safe }

let clamped r (bounds : range) = { low = max bounds.low (min r.low bounds.high); high = min bounds.high (max r.high bounds.low) }

type site = Sum | Compound | Step | Divisor

type writes = { mutable values : expression list; mutable up : bool; mutable down : bool; mutable other : bool }

type resolution = Resolving | Resolved of range

type t = {
  facts : Program_facts.t;
  writes : writes Bindings.t;
  locals : resolution Bindings.t;
  ranges : range option Program_facts.Node_table.t;
  sites : (int * site, range) Hashtbl.t;
  items : range Bindings.t;
  afar : unit Bindings.t;
}

let binding_integer_type (facts : Program_facts.t) binding =
  match Program_facts.Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some (Kava_types.Whole integer_type) -> Some integer_type
      | _ -> None)

let binding_type_range facts binding = Option.map type_range (binding_integer_type facts binding)

let is_count (e : expression) : bool = match literal_range e with Some r -> r.low >= 0 | None -> false

let sum_range a b ~add = if add then { low = a.low + b.low; high = a.high + b.high } else { low = a.low - b.high; high = a.high - b.low }

let rec expression_range t (e : expression) : range option =
  match Program_facts.Node_table.find_opt t.ranges e with
  | Some r -> r
  | None ->
      let r = Option.map (fun r -> clamped r (type_range I64)) (found_range t e) in
      Program_facts.Node_table.replace t.ranges e r;
      r

and found_range t (e : expression) : range option =
  let both left right f = match expression_range t left, expression_range t right with Some a, Some b -> Some (f a b) | _ -> None in
  match literal_range e, e with
  | Some r, _ -> Some r
  | None, Number _ -> None
  | None, Unary { operator = Negate; operand; _ } -> Option.map (fun r -> { low = - r.high; high = - r.low }) (expression_range t operand)
  | None, Name (_, Local { binding; _ }, _) -> local_range t binding
  | None, Member { receiver; key = "length"; _ } -> (
      match Node_kinds.natural t.facts receiver with
      | Some (Value_kind.Array _) -> Some { low = 0; high = safe }
      | Some Value_kind.Text -> Some { low = 0; high = Builtin_table.longest_text }
      | _ -> None)
  | None, Call { callee = Member { receiver; key; _ }; _ } when Node_kinds.natural t.facts receiver = Some Value_kind.Text -> (
      match Option.bind (Builtin_table.text_method_named key) (fun m -> Builtin_table.text_answer_range (Builtin_table.text_facts m).answer) with
      | Some (low, high) -> Some { low; high }
      | None -> integer_range t e)
  | None, Binary { operator = (Add | Subtract) as operator; left; right; _ } -> both left right (sum_range ~add:(operator = Add))
  | None, Binary { operator = Remainder; left; right; _ } -> (
      match expression_range t left, expression_range t right with
      | Some a, Some b ->
          let divisor = max (abs b.low) (abs b.high) in
          if divisor = 0 then integer_range t e
          else
            let size = min (divisor - 1) (max (abs a.low) (abs a.high)) in
            Some (if a.low >= 0 then { low = 0; high = size } else if a.high <= 0 then { low = - size; high = 0 } else { low = - size; high = size })
      | _ -> None)
  | None, Conditional (_, yes, no) -> both yes no hull
  | None, _ -> integer_range t e

and integer_range t (e : expression) : range option =
  match Node_kinds.natural t.facts e with Some Value_kind.Integer -> Some (type_range I64) | _ -> None

and local_range t binding : range option =
  match binding_type_range t.facts binding with
  | None -> None
  | Some bounds -> (
      match Bindings.find_opt t.locals binding, Bindings.find_opt t.writes binding with
      | Some (Resolved r), _ -> Some r
      | Some Resolving, _ -> Some bounds
      | None, None -> Some (match Bindings.find_opt t.items binding with Some r -> clamped r bounds | None -> bounds)
      | None, Some w when w.other -> Bindings.replace t.locals binding (Resolved bounds); Some bounds
      | None, Some w ->
          Bindings.replace t.locals binding Resolving;
          let value r e = match r, expression_range t e with Some r, Some v -> Some (hull r v) | _ -> None in
          let r =
            match List.fold_left value (Some { low = 0; high = 0 }) w.values with
            | None -> bounds
            | Some r -> clamped { low = (if w.down then bounds.low else r.low); high = (if w.up then bounds.high else r.high) } bounds
          in
          Bindings.replace t.locals binding (Resolved r);
          Some r)

let pattern_leaves (pattern : pattern) add =
  let rec walk (p : pattern) =
    match p with
    | Leaf (To_name (_, Local { binding; _ }, _)) -> add binding
    | Leaf _ -> ()
    | Array_pattern (items, rest) ->
        List.iter (function Item { pattern = inner; _ } -> walk inner | Hole -> ()) items;
        Option.iter walk rest
    | Object_pattern (properties, rest) ->
        List.iter (fun (property : property_pattern) -> walk property.value.pattern) properties;
        Option.iter walk rest
  in
  walk pattern

let written_afar (statements : statement list) =
  let afar = Bindings.create 16 in
  let parameters_declared declared (f : _ function_shape) =
    List.iteri (fun i _ -> Bindings.replace declared (Binding.nth f.base i) ()) (Ast.parameter_bindings f.parameters)
  in
  let checked (f : _ function_shape) =
    let declared = Bindings.create 16 and written = Bindings.create 16 in
    let declare b = Bindings.replace declared b () in
    parameters_declared declared f;
    Local_writes.iter
      ~each:(function
        | Tree_nodes.A_statement ((Declare _ | Declare_owned _) as declaring) -> let declarators = Ast.declarators declaring in List.iter (fun (d : declarator) -> pattern_leaves d.pattern declare) declarators
        | Tree_nodes.A_statement (For_of { pattern; _ }) -> pattern_leaves pattern declare
        | Tree_nodes.A_statement (Function_declaration { definition; slot }) -> (
            parameters_declared declared definition;
            match slot with Local { binding; _ } -> declare binding | _ -> ())
        | Tree_nodes.An_expression (Function g) -> parameters_declared declared g
        | _ -> ())
      (fun b _ -> Bindings.replace written b ())
      f.statements;
    Bindings.iter (fun b () -> if not (Bindings.mem declared b) then Bindings.replace afar b ()) written
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Function_declaration { definition; _ }) -> checked definition
      | Tree_nodes.An_expression (Function g) -> checked g
      | _ -> ())
    statements;
  afar

type owner = Of_expression of expression | Of_write of write

let same_owner (a : owner) (b : owner) : bool = match a, b with Of_expression x, Of_expression y -> x == y | Of_write x, Of_write y -> x == y | _ -> false

let step_site (step : write) =
  match step with
  | Update { position; _ } -> Some ((position.offset, Step), Of_write step)
  | Assign { operator = Combine _; position; _ } -> Some ((position.offset, Compound), Of_write step)
  | Assign { operator = Set; value = Plain_value (Binary { position; _ } as sum); _ } -> Some ((position.offset, Sum), Of_expression sum)
  | _ -> None

let writes_by_local (statements : statement list) =
  let writes = Bindings.create 64 in
  let declared = Bindings.create 64 in
  let entry binding =
    match Bindings.find_opt writes binding with
    | Some w -> w
    | None -> let w = { values = []; up = false; down = false; other = false } in Bindings.replace writes binding w; w
  in
  let is_self binding (e : expression) : bool = match e with Name (_, Local { binding = b; _ }, _) -> Binding.compare b binding = 0 | _ -> false in
  Local_writes.iter
    (fun binding (write : Local_writes.write) ->
      let w = entry binding in
      match write with
      | Declared init -> Bindings.replace declared binding (); Option.iter (fun e -> w.values <- e :: w.values) init
      | Stepped Increment -> w.up <- true
      | Stepped Decrement -> w.down <- true
      | Assigned (Combine Add, c) when is_count c -> w.up <- true
      | Assigned (Combine Subtract, c) when is_count c -> w.down <- true
      | Assigned (Set, Binary { operator = Add; left; right = c; _ }) when is_self binding left && is_count c -> w.up <- true
      | Assigned (Set, Binary { operator = Subtract; left; right = c; _ }) when is_self binding left && is_count c -> w.down <- true
      | Assigned (Set, e) -> w.values <- e :: w.values
      | Assigned ((Combine _ | Logically _), _) | Bound -> w.other <- true)
    statements;
  Bindings.filter_map_inplace (fun binding w -> if Bindings.mem declared binding then Some w else None) writes;
  writes

let is_own_local t binding : bool =
  (not (Program_facts.Binding_table.mem t.facts.top_level binding)) && not (Bindings.mem t.afar binding)

let step_range t (loop : Stepped_loops.t) =
  let facts = t.facts in
  let integer_test =
    match loop.test with
    | Binary { operator; left; right; _ } -> Node_kinds.compared facts ~operator left right = Node_kinds.Compared Value_kind.Integer
    | _ -> false
  in
  let own = is_own_local t loop.index in
  match integer_test && own, binding_type_range facts loop.index, expression_range t loop.limit with
  | true, Some index, Some limit -> (
      match loop.bound, loop.direction with
      | Below, Up -> Some { low = index.low; high = limit.high }
      | At_most, Up -> Some { low = index.low; high = limit.high + 1 }
      | Above, Down -> Some { low = limit.low; high = index.high }
      | At_least, Down -> Some { low = limit.low - 1; high = index.high }
      | (Below | At_most), Down | (Above | At_least), Up -> None)
  | _ -> None

let item_ranges arrays (statements : statement list) =
  let ranges = Bindings.create 8 in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement s -> (
          match Constant_arrays.walked arrays s with
          | Some { name; items } -> (
              match List.filter_map literal_range items with
              | first :: rest when List.length rest + 1 = List.length items -> Bindings.replace ranges name (List.fold_left hull first rest)
              | _ -> ())
          | None -> ())
      | _ -> ())
    statements;
  ranges

let meet a b = { low = max a.low b.low; high = min a.high b.high }

let of_program (facts : Program_facts.t) ~(arrays : Constant_arrays.t) (statements : statement list) : t =
  let writes = writes_by_local statements in
  let afar = written_afar statements in
  let t = { facts; writes; locals = Bindings.create 64; ranges = Program_facts.Node_table.create 256; sites = Hashtbl.create 64; items = item_ranges arrays statements; afar } in
  let owners = Hashtbl.create 64 in
  let owned ((offset, _) as key) (node : owner) =
    match Hashtbl.find_opt owners key with
    | Some had when not (same_owner had node) -> failwith (Printf.sprintf "kava bug: Range_facts: two nodes at byte %d hold one trap site" offset)
    | Some _ -> ()
    | None -> Hashtbl.replace owners key node
  in
  let proved key r = Hashtbl.replace t.sites key (match Hashtbl.find_opt t.sites key with Some had -> meet had r | None -> r) in
  let site key node a b ~add = owned key node; match a, b with Some a, Some b -> proved key (sum_range a b ~add) | _ -> () in
  let one = Some { low = 1; high = 1 } in
  let divisor (position : Source_position.t) node e = owned (position.offset, Divisor) node; Option.iter (fun r -> Hashtbl.replace t.sites (position.offset, Divisor) r) (literal_range e) in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator = Remainder; right; position; _ } as node) -> divisor position (Of_expression node) right
      | Tree_nodes.A_write (Assign { operator = Combine Remainder; value = (Plain_value value | Handed_value value); position; _ } as node) -> divisor position (Of_write node) value
      | Tree_nodes.An_expression (Call { callee = Name (("div_trunc" | "div_floor"), (Global _ | Undeclared), at); arguments = [ (Single _ | Handed_argument _ | Inout_argument _ | Lent_argument { place = _; _ }); (Single b | Handed_argument b | Inout_argument b | Lent_argument { place = b; _ }) ]; _ } as node) -> divisor at (Of_expression node) b
      | Tree_nodes.An_expression (Binary { operator = (Add | Subtract) as operator; left; right; position; _ } as node) ->
          site (position.offset, Sum) (Of_expression node) (expression_range t left) (expression_range t right) ~add:(operator = Add)
      | Tree_nodes.A_write (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine ((Add | Subtract) as operator); value = (Plain_value value | Handed_value value); position; _ } as node) ->
          site (position.offset, Compound) (Of_write node) (local_range t binding) (expression_range t value) ~add:(operator = Add)
      | Tree_nodes.A_write (Update { target = To_name (_, Local { binding; _ }, _); step; position; _ } as node) ->
          site (position.offset, Step) (Of_write node) (local_range t binding) one ~add:(step = Increment)
      | Tree_nodes.A_statement s -> (
          match Stepped_loops.of_loop s with
          | Some loop -> (
              match step_site loop.step, step_range t loop with
              | Some (key, node), Some r -> owned key node; proved key r
              | _ -> ())
          | None -> ())
      | _ -> ())
    statements;
  t

let is_safe t (trap : Trap.t) : bool =
  let site =
    match trap.operation with
    | Integer_trap (Overflow, integer_type) -> Some (Sum, integer_type)
    | Integer_trap (Compound (Add_assign | Subtract_assign), integer_type) -> Some (Compound, integer_type)
    | Integer_trap (Stepped _, integer_type) -> Some (Step, integer_type)
    | _ -> None
  in
  match site with
  | None -> false
  | Some (site, integer_type) -> (
      match Hashtbl.find_opt t.sites (trap.position.offset, site) with
      | Some r -> let bounds = type_range integer_type in r.low >= bounds.low && r.high <= bounds.high
      | None -> false)

let divisor_range t (trap : Trap.t) : range option =
  match trap.operation with
  | Integer_trap ((Remainder | Compound Remainder_assign | Divided | Floored), _) -> Hashtbl.find_opt t.sites (trap.position.offset, Divisor)
  | _ -> None
