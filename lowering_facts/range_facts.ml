(* The ranges integers can take (the wasm design's 5.3): the one home of
   the facts that prove an add's, a subtract's or a step's check can't
   fire. of_program is the one entry, one walk of the program; is_safe the
   one question, which Lower_traps.is_written asks by the trap's key;
   Small_products asks expression_range for its operands' ranges.

   Every value of an integer type lies inside that type's range, i64's
   +-(2^53 - 1): every check holds it, and the export boundary checks what
   a page passes. So every range here is clamped to its type's, which also
   keeps OCaml's 63-bit ints exact. Only integers have ranges: a number's
   or a string's expression or local has no fact (None), by construction. A site's own range (a sum's, a step's)
   is not clamped: it is what is tested against its trap's type.

   The facts, an allow-list; any other integer has its type's whole range:

   - an expression (expression_range): a whole literal; `-e`; a local (below);
     an array's or a string's `.length` (0 up); `a + b` and `a - b`, the
     ranges' sums; `a % b` (JavaScript's: the sign of a, its size below
     b's largest size and at most a's), no fact for a divisor of only 0; a
     conditional, the hull of its arms.
   - a local declared by a declarator: the hull of 0 (a read before its
     first write sees 0: BACKENDS' OBLIGATION, every backend starts each
     local and each global at 0, as wasm does by itself and x86 must by
     its own code; this proof and Small_products' rest on it) and every
     value written to it anywhere in
     the program (Local_writes, the one home of what writes a local), a
     closure's write and a top-level function's included; a
     step up (x++, x += c, x = x + c, c a whole literal at least 0) takes
     it to its type's largest, a step down to its smallest; any other
     write (a compound of anything else, a destructuring's or a for-of's
     pattern) gives its type's range, as does a parameter. Resolved on
     demand: a local met again while its own range is being found (x = y,
     y = x) has its type's range there, which every range it feeds holds.
   - a loop's step (Stepped_loops, the one recognizer): in
     `for (...; i < E; i++)` the step runs with i unchanged since the
     test, so i + 1 <= E's largest. The test compares two integers
     (Node_kinds.compared), never as doubles; a step up under < or <=, down
     under > or >=; <= needs E's largest below the type's, >= its smallest
     above it; i is no top-level binding (a function the body calls could
     write one), and no function writes i but its own (written_afar), so no
     call in the body can move it. Only E's value at the test matters, so a
     limit the body writes is still sound: its range holds every value.

   - a for-of's name over an array that holds its literal's items for its
     whole life, written by nothing but its head (Constant_arrays.walked,
     the one home of that question): the hull of the items. This range
     reaches sums and steps; it does not reach Narrow_division.planned,
     which reads a literal divisor alone (divisor_range), so a division by
     such a name keeps its zero test.
   - a division's divisor (divisor_range): a whole literal's one value,
     so a nonzero literal divisor needs no zero test (Narrow_division).

   Not proved, and why: `row * width + right` in squares needs the
   relation row * width = i - left and a bound on i + width, which
   ranges alone can't give; a chain of adds of array items (fib's
   `a[i] + b[i] + carry`) needs the items' ranges.

   It is the interim home of these facts: the contracts' prover (U7,
   LANGUAGE.md 2.15) will know each integer's interval and pair bounds at
   each place, and absorbs this module when it lands. *)

open Ast

module Bindings = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

(* An integer range. *)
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

(* Where a proved range sits: a `+` or `-` (its Overflow trap), a
   compound `+=` or `-=` (Compound), a step (Stepped), a division's
   divisor (Divisor: a `%`'s, a `%=`'s, a divTrunc's or a divFloor's);
   each keyed by its node's offset, as its trap is (a trap names no node).
   So the key must name one node: of_program stops, naming the offset, when
   two nodes meet at one key, never letting one's range stand for the
   other's. *)
type site = Sum | Compound | Step | Divisor

(* A declared local's writes: the values written, and whether it is ever
   stepped up, down, or written some other way. *)
type writes = { mutable values : expression list; mutable up : bool; mutable down : bool; mutable other : bool }

type resolution = Resolving | Resolved of range

type t = {
  facts : Program_facts.t;
  writes : writes Bindings.t;  (* each local a declarator declares *)
  locals : resolution Bindings.t;  (* each local's range, found on demand *)
  ranges : range option Program_facts.Node_table.t;  (* each expression's range, found once *)
  sites : (int * site, range) Hashtbl.t;
  items : range Bindings.t;  (* each for-of's name over a Constant_arrays array: its items' hull *)
  afar : unit Bindings.t;  (* the bindings some function writes that it doesn't declare (written_afar) *)
}

(* A binding's integer type, from its declaring name's shape. *)
let binding_integer_type (facts : Program_facts.t) binding =
  match Program_facts.Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some (Kava_types.Whole integer_type) -> Some integer_type
      | _ -> None)

let binding_type_range facts binding = Option.map type_range (binding_integer_type facts binding)

(* Whether [e] is a whole literal at least 0. *)
let is_count (e : expression) : bool = match literal_range e with Some r -> r.low >= 0 | None -> false

(* a + b's range (or a - b's, with [add] false): the one home of the sum. *)
let sum_range a b ~add = if add then { low = a.low + b.low; high = a.high + b.high } else { low = a.low - b.high; high = a.high - b.low }

(* An integer expression's range (the header's facts), clamped to
   +-(2^53 - 1); None for an expression that isn't an integer (a number, a
   string), which has no fact. *)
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
      | Some (Value_kind.Array _ | Value_kind.Text) -> Some { low = 0; high = safe }
      | _ -> None)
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

(* Any integer expression's range, +-(2^53 - 1); None for one of another
   kind. *)
and integer_range t (e : expression) : range option =
  match Node_kinds.natural t.facts e with Some Value_kind.Integer -> Some (type_range I64) | _ -> None

(* An integer local's range (the header's rule); its type's for a local
   no declarator declares (a parameter) or one met again while its own
   range is being found; None for a local of no integer type. *)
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

(* Each binding [pattern] names, given to [add]. *)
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

(* The bindings some function writes that it doesn't declare: written
   from afar, as a closure's write of its outer function's local, or a
   function's of a top-level binding. A function's own locals are its
   parameters, its declarations and those of the functions inside it (a
   write by an inner function of a local the outer declares is the inner
   function's, from afar). Every write Local_writes names counts. Its
   top-level half (a function's write of a top-level variable) overlaps
   the middle's Global_uses (Global_uses.is_given_new_value); the closure
   half, a write of an outer function's local, is this walk's alone. *)
let written_afar (statements : statement list) =
  let afar = Bindings.create 16 in
  let parameters_declared declared (f : _ function_shape) =
    List.iteri (fun i _ -> Bindings.replace declared (Binding.nth f.base i) ()) f.parameters.names
  in
  let checked (f : _ function_shape) =
    let declared = Bindings.create 16 and written = Bindings.create 16 in
    let declare b = Bindings.replace declared b () in
    parameters_declared declared f;
    Local_writes.iter
      ~each:(function
        | Tree_nodes.A_statement (Declare (_, declarators)) -> List.iter (fun (d : declarator) -> pattern_leaves d.pattern declare) declarators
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

(* The step's site, keyed as its trap is, with the node its trap is at
   (the Update, the Assign, or the Set's Binary), as the sites' walk meets
   it. *)
let step_site (step : expression) =
  match step with
  | Update { position; _ } -> Some ((position.offset, Step), step)
  | Assign { operator = Combine _; position; _ } -> Some ((position.offset, Compound), step)
  | Assign { operator = Set; value = Binary { position; _ } as sum; _ } -> Some ((position.offset, Sum), sum)
  | _ -> None

(* Every write of every local a declarator declares, by kind (the
   header's), from Local_writes. A binding no declarator declares (a
   parameter, a for-of's) has none here: its type's range. *)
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

(* Whether [binding] is a local only its own function's code writes: no
   top-level binding (a function the code calls could write one), and none
   another function writes (written_afar: a closure's write of it). So no
   call can move it. The one test of a loop's owned index: step_range's,
   and Wrapped_remainders' index and divisor. *)
let is_own_local t binding : bool =
  (not (Program_facts.Binding_table.mem t.facts.top_level binding)) && not (Bindings.mem t.afar binding)

(* The range a loop's step leaves, where its test bounds it (the header's
   allow-list); None where it doesn't. *)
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

(* Each for-of's name Constant_arrays.walked answers for: the hull of its
   items (none when an item is past 2^53 - 1, which has no literal range). *)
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

(* Two ranges a site has, each sound: what both allow. *)
let meet a b = { low = max a.low b.low; high = min a.high b.high }

(* The ranges of a program: one walk for the locals' writes, one for the
   functions' writes, one for the sites and the loops. *)
let of_program (facts : Program_facts.t) ~(arrays : Constant_arrays.t) (statements : statement list) : t =
  let writes = writes_by_local statements in
  let afar = written_afar statements in
  let t = { facts; writes; locals = Bindings.create 64; ranges = Program_facts.Node_table.create 256; sites = Hashtbl.create 64; items = item_ranges arrays statements; afar } in
  (* Each key's node, met before its range is written: a second node at
     one key stops the walk (the same node met again, a loop's step, meets
     its ranges). *)
  let owners = Hashtbl.create 64 in
  let owned ((offset, _) as key) (node : expression) =
    match Hashtbl.find_opt owners key with
    | Some had when had != node -> failwith (Printf.sprintf "kava bug: Range_facts: two nodes at byte %d hold one trap site" offset)
    | Some _ -> ()
    | None -> Hashtbl.replace owners key node
  in
  let proved key r = Hashtbl.replace t.sites key (match Hashtbl.find_opt t.sites key with Some had -> meet had r | None -> r) in
  let site key node a b ~add = owned key node; match a, b with Some a, Some b -> proved key (sum_range a b ~add) | _ -> () in
  let one = Some { low = 1; high = 1 } in
  let divisor (position : Lexer.source_position) node e = owned (position.offset, Divisor) node; Option.iter (fun r -> Hashtbl.replace t.sites (position.offset, Divisor) r) (literal_range e) in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator = Remainder; right; position; _ } as node) -> divisor position node right
      | Tree_nodes.An_expression (Assign { operator = Combine Remainder; value; position; _ } as node) -> divisor position node value
      | Tree_nodes.An_expression (Call { callee = Name (("divTrunc" | "divFloor"), (Global _ | Undeclared), at); arguments = [ Single _; Single b ]; _ } as node) -> divisor at node b
      | Tree_nodes.An_expression (Binary { operator = (Add | Subtract) as operator; left; right; position; _ } as node) ->
          site (position.offset, Sum) node (expression_range t left) (expression_range t right) ~add:(operator = Add)
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine ((Add | Subtract) as operator); value; position; _ } as node) ->
          site (position.offset, Compound) node (local_range t binding) (expression_range t value) ~add:(operator = Add)
      | Tree_nodes.An_expression (Update { target = To_name (_, Local { binding; _ }, _); step; position; _ } as node) ->
          site (position.offset, Step) node (local_range t binding) one ~add:(step = Increment)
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

(* Whether [trap]'s check can't fire: a sum's, a compound `+=`'s or
   `-=`'s, or a step's whose site's proved range lies inside its type. *)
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

(* The divisor of [trap]'s division (a `%`, a `%=`, a divTrunc or a
   divFloor), when it is a whole literal: its one value. None for any other
   divisor or trap. Narrow_division.planned reads it. *)
let divisor_range t (trap : Trap.t) : range option =
  match trap.operation with
  | Integer_trap ((Remainder | Compound Remainder_assign | Divided | Floored), _) -> Hashtbl.find_opt t.sites (trap.position.offset, Divisor)
  | _ -> None
