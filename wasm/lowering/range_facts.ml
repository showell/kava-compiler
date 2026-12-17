(* The ranges integers can take (the wasm design's 5.3): the one home of
   the facts that prove an add's, a subtract's or a step's check can't
   fire. of_program is the one entry, one walk of the program; is_safe the
   one question, which Lower_traps.is_written asks by the trap's key;
   Small_products asks range_of for its operands' ranges.

   Every value of an integer type lies inside that type's range, i64's
   +-(2^53 - 1): every check holds it, and the export boundary checks what
   a page passes. So every range here is clamped to its type's, which also
   keeps OCaml's 63-bit ints exact. A site's own range (a sum's, a step's)
   is not clamped: it is what is tested against its trap's type.

   The facts, an allow-list; anything else has its type's whole range:

   - an expression (range_of): a whole literal; `-e`; a local (below);
     an array's or a string's `.length` (0 up); `a + b` and `a - b`, the
     ranges' sums; `a % b` (JavaScript's: the sign of a, its size below
     b's largest size and at most a's), no fact for a divisor of only 0; a
     conditional, the hull of its arms.
   - a local declared by a declarator: the hull of 0 (a read before its
     first write sees wasm's 0) and every value written to it anywhere in
     the program, a closure's write and a top-level function's included; a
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
  | Number (f, _) when Float.is_integer f && Float.abs f <= Float.of_int safe ->
      let n = Float.to_int f in
      Some { low = n; high = n }
  | _ -> None

let hull a b = { low = min a.low b.low; high = max a.high b.high }

let type_range (integer_type : Kava_integers.integer_type) =
  match integer_type with I32 -> { low = -2147483648; high = 2147483647 } | I64 -> { low = -safe; high = safe }

let clamped r (bounds : range) = { low = max bounds.low (min r.low bounds.high); high = min bounds.high (max r.high bounds.low) }

(* Where a proved range sits: a `+` or `-` (its Overflow trap), a
   compound `+=` or `-=` (Compound), a step (Stepped); each keyed by its
   node's offset, as its trap is. *)
type site = Sum | Compound | Step

(* A declared local's writes: the values written, and whether it is ever
   stepped up, down, or written some other way. *)
type writes = { mutable values : expression list; mutable up : bool; mutable down : bool; mutable other : bool }

type resolution = Resolving | Resolved of range

type t = {
  facts : Program_facts.t;
  writes : writes Bindings.t;  (* each local a declarator declares *)
  locals : resolution Bindings.t;  (* each local's range, found on demand *)
  ranges : range Program_facts.Node_table.t;  (* each expression's range, found once *)
  sites : (int * site, range) Hashtbl.t;
}

(* A binding's integer type, from its declaring name's shape. *)
let binding_integer_type (facts : Program_facts.t) binding =
  match Program_facts.Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some (Kava_types.Whole integer_type) -> Some integer_type
      | _ -> None)

let binding_type_range facts binding = type_range (Option.value ~default:Kava_integers.I64 (binding_integer_type facts binding))

(* Whether [e] is a whole literal at least 0. *)
let is_count (e : expression) = match literal_range e with Some r -> r.low >= 0 | None -> false

let rec range_of t (e : expression) : range =
  match Program_facts.Node_table.find_opt t.ranges e with
  | Some r -> r
  | None ->
      let r = clamped (found_range t e) (type_range I64) in
      Program_facts.Node_table.replace t.ranges e r;
      r

and found_range t (e : expression) : range =
  let whole = type_range I64 in
  match literal_range e, e with
  | Some r, _ -> r
  | None, Unary { operator = Negate; operand; _ } -> let r = range_of t operand in { low = - r.high; high = - r.low }
  | None, Name (_, Local { binding; _ }, _) -> local_range t binding
  | None, Member { receiver; key = "length"; _ } -> (
      match Node_kinds.natural t.facts receiver with Some (Value_kind.Array_boxed _ | Value_kind.Text_boxed) -> { low = 0; high = safe } | _ -> whole)
  | None, Binary { operator = Add; left; right; _ } -> let a = range_of t left and b = range_of t right in { low = a.low + b.low; high = a.high + b.high }
  | None, Binary { operator = Subtract; left; right; _ } -> let a = range_of t left and b = range_of t right in { low = a.low - b.high; high = a.high - b.low }
  | None, Binary { operator = Remainder; left; right; _ } ->
      let a = range_of t left and b = range_of t right in
      let divisor = max (abs b.low) (abs b.high) in
      if divisor = 0 then whole
      else
        let size = min (divisor - 1) (max (abs a.low) (abs a.high)) in
        if a.low >= 0 then { low = 0; high = size } else if a.high <= 0 then { low = - size; high = 0 } else { low = - size; high = size }
  | None, Conditional (_, yes, no) -> hull (range_of t yes) (range_of t no)
  | None, _ -> whole

(* A local's range (the header's rule); its type's for a local no
   declarator declares (a parameter) or one met again while its own range
   is being found. *)
and local_range t binding : range =
  let bounds = binding_type_range t.facts binding in
  match Bindings.find_opt t.locals binding, Bindings.find_opt t.writes binding with
  | Some (Resolved r), _ -> r
  | Some Resolving, _ | None, None -> bounds
  | None, Some w when w.other -> Bindings.replace t.locals binding (Resolved bounds); bounds
  | None, Some w ->
      Bindings.replace t.locals binding Resolving;
      let r = List.fold_left (fun r e -> hull r (range_of t e)) { low = 0; high = 0 } w.values in
      let r = { low = (if w.down then bounds.low else r.low); high = (if w.up then bounds.high else r.high) } in
      let r = clamped r bounds in
      Bindings.replace t.locals binding (Resolved r);
      r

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
   function's, from afar). Every write counts: an assignment, a step, a
   destructuring's or a for-of's pattern. *)
let written_afar (statements : statement list) =
  let afar = Bindings.create 16 in
  let parameters_declared declared (f : _ function_shape) =
    List.iteri (fun i _ -> Bindings.replace declared (Binding.nth f.base i) ()) f.parameters.names
  in
  let checked (f : _ function_shape) =
    let declared = Bindings.create 16 and written = Bindings.create 16 in
    let declare b = Bindings.replace declared b () and write b = Bindings.replace written b () in
    parameters_declared declared f;
    Tree_nodes.iter
      (function
        | Tree_nodes.A_statement (Declare (_, declarators)) -> List.iter (fun (d : declarator) -> pattern_leaves d.pattern declare) declarators
        | Tree_nodes.A_statement (For_of { pattern; _ }) -> pattern_leaves pattern declare
        | Tree_nodes.A_statement (Function_declaration { definition; slot }) -> (
            parameters_declared declared definition;
            match slot with Local { binding; _ } -> declare binding | _ -> ())
        | Tree_nodes.An_expression (Function g) -> parameters_declared declared g
        | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ }) -> write binding
        | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> write binding
        | _ -> ())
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

(* The step's site, keyed as its trap is. *)
let step_site (step : expression) =
  match step with
  | Update { position; _ } -> Some (position.offset, Step)
  | Assign { operator = Combine _; position; _ } -> Some (position.offset, Compound)
  | Assign { operator = Set; value = Binary { position; _ }; _ } -> Some (position.offset, Sum)
  | _ -> None

(* Every write of every local a declarator declares (the header's kinds),
   by one walk. A declarator's own leaves are found by their names'
   offsets, so the walk's visit of the same leaves as patterns isn't
   counted again. *)
let writes_of (statements : statement list) =
  let writes = Bindings.create 64 in
  let declared = Bindings.create 64 in
  let declared_at = Hashtbl.create 64 in
  let entry binding =
    match Bindings.find_opt writes binding with
    | Some w -> w
    | None -> let w = { values = []; up = false; down = false; other = false } in Bindings.replace writes binding w; w
  in
  let other binding = (entry binding).other <- true in
  let step binding ~up = let w = entry binding in if up then w.up <- true else w.down <- true in
  let value binding e = let w = entry binding in w.values <- e :: w.values in
  let is_self binding (e : expression) = match e with Name (_, Local { binding = b; _ }, _) -> Binding.compare b binding = 0 | _ -> false in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Declare (_, declarators)) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern with
              | Leaf (To_name (_, Local { binding; _ }, position)) ->
                  Hashtbl.replace declared_at position.offset ();
                  Bindings.replace declared binding ();
                  (match d.init with Some e -> value binding e | None -> ignore (entry binding))
              | _ -> ())
            declarators
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, position))) ->
          if not (Hashtbl.mem declared_at position.offset) then other binding
      | Tree_nodes.An_expression (Update { target = To_name (_, Local { binding; _ }, _); step = s; _ }) -> step binding ~up:(s = Increment)
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); operator; value = e; _ }) -> (
          match operator, e with
          | Combine Add, c when is_count c -> step binding ~up:true
          | Combine Subtract, c when is_count c -> step binding ~up:false
          | Set, Binary { operator = Add; left; right = c; _ } when is_self binding left && is_count c -> step binding ~up:true
          | Set, Binary { operator = Subtract; left; right = c; _ } when is_self binding left && is_count c -> step binding ~up:false
          | Set, _ -> value binding e
          | (Combine _ | Logically _), _ -> other binding)
      | _ -> ())
    statements;
  (* A binding no declarator declares (a parameter, a for-of's) keeps its
     type's range: its first value comes from outside the writes seen. *)
  Bindings.filter_map_inplace (fun binding w -> if Bindings.mem declared binding then Some w else None) writes;
  writes

(* The range a loop's step leaves, where its test bounds it (the header's
   allow-list); None where it doesn't. *)
let step_range t afar (loop : Stepped_loops.t) =
  let facts = t.facts in
  let integer_test =
    match loop.test with
    | Binary { left; right; _ } -> Node_kinds.compared facts left right = Node_kinds.Compared Value_kind.I64
    | _ -> false
  in
  let own = not (Program_facts.Binding_table.mem facts.top_level loop.index) && not (Bindings.mem afar loop.index) in
  if not (integer_test && own) then None
  else
    let index = binding_type_range facts loop.index in
    let limit = range_of t loop.limit in
    match loop.bound, loop.direction with
    | Below, Up -> Some { low = index.low; high = limit.high }
    | At_most, Up -> Some { low = index.low; high = limit.high + 1 }
    | Above, Down -> Some { low = limit.low; high = index.high }
    | At_least, Down -> Some { low = limit.low - 1; high = index.high }
    | (Below | At_most), Down | (Above | At_least), Up -> None

(* Two ranges a site has, each sound: what both allow. *)
let meet a b = { low = max a.low b.low; high = min a.high b.high }

(* The ranges of a program: one walk for the locals' writes, one for the
   functions' writes, one for the sites and the loops. *)
let of_program (facts : Program_facts.t) (statements : statement list) : t =
  let writes = writes_of statements in
  let t = { facts; writes; locals = Bindings.create 64; ranges = Program_facts.Node_table.create 256; sites = Hashtbl.create 64 } in
  let afar = written_afar statements in
  let proved key r = Hashtbl.replace t.sites key (match Hashtbl.find_opt t.sites key with Some had -> meet had r | None -> r) in
  let sum a b ~add = if add then { low = a.low + b.low; high = a.high + b.high } else { low = a.low - b.high; high = a.high - b.low } in
  let one = { low = 1; high = 1 } in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator = (Add | Subtract) as operator; left; right; position; _ }) ->
          proved (position.offset, Sum) (sum (range_of t left) (range_of t right) ~add:(operator = Add))
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine ((Add | Subtract) as operator); value; position; _ }) ->
          proved (position.offset, Compound) (sum (local_range t binding) (range_of t value) ~add:(operator = Add))
      | Tree_nodes.An_expression (Update { target = To_name (_, Local { binding; _ }, _); step; position; _ }) ->
          proved (position.offset, Step) (sum (local_range t binding) one ~add:(step = Increment))
      | Tree_nodes.A_statement s -> (
          match Stepped_loops.of_loop s with
          | Some loop -> (
              match step_site loop.step, step_range t afar loop with
              | Some key, Some r -> proved key r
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
