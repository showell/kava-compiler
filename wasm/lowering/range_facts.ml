(* The ranges integers can take (the wasm design's 5.3): the one home of
   the facts that prove an add's, a subtract's or a step's check can't
   fire. Small_products asks it for its operands' ranges; Lower_traps.is_written
   asks it (and Small_products) whether a check is written at all, by the
   trap's key: of_program is the one entry, is_safe the one question.

   The locals whose every write leaves a bounded range (a whole literal,
   or a conditional of two), which Small_products read first.

   A loop's step (Stepped_loops, the one recognizer): in
   `for (...; i < E; i++)` the step runs with i unchanged since the test,
   so i + 1 <= E's largest value, inside i's type when E's range is. The
   allow-list: the test compares two integers (Node_kinds.compared), never
   as doubles; a step up under < or <=, down under > or >=; <= needs E's
   largest below the type's, >= its smallest above it; i is no top-level
   binding (a function the body calls could write one), and no function
   writes i but its own (written_afar), so no call in the body can move it.
   Only E's value at the test matters, so a limit the body writes is still
   sound: every value E takes lies in its range. E's range: a whole
   literal, a bounded local, else its type's (an i32's, or +-(2^53 - 1)).

   Every value of an integer type lies inside that type's range, i64's
   +-(2^53 - 1) (every check holds it, and the export boundary checks what
   a page passes). It is the interim home of these facts: the
   contracts' prover (U7, LANGUAGE.md 2.15) will know each integer's
   interval and pair bounds at each place, and absorbs this module when it
   lands. *)

open Ast

module Bindings = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

(* An integer range, both ends inside ±(2^53 - 1). *)
type range = { low : int; high : int }

let safe = 9007199254740991

let literal_range (e : expression) =
  match e with
  | Number (f, _) when Float.is_integer f && Float.abs f <= Float.of_int safe ->
      let n = Float.to_int f in
      Some { low = n; high = n }
  | _ -> None

let hull a b = { low = min a.low b.low; high = max a.high b.high }

(* The range a write leaves: a whole literal, or a conditional of two. *)
let written_range (e : expression) =
  match e with
  | Conditional (_, yes, no) -> (
      match literal_range yes, literal_range no with Some a, Some b -> Some (hull a b) | _ -> None)
  | _ -> literal_range e

(* The locals every write of which leaves a bounded range, with the hull.
   A binding is kept only when it is declared once, by a plain declarator
   with an initializer, and every other write is a plain `=`: any other
   pattern that binds it (a parameter's, a destructuring's, a for-of's), a
   compound assignment or a step spoils it. A parameter is never declared
   by a declarator, so it is never kept. *)
let local_ranges (statements : statement list) =
  let ranges = Bindings.create 64 in
  let spoiled = Bindings.create 64 in
  let declared = Bindings.create 64 in
  let bound_by_patterns = Bindings.create 64 in
  let count table binding = Bindings.replace table binding (1 + Option.value ~default:0 (Bindings.find_opt table binding)) in
  let wrote binding value =
    match written_range value with
    | Some r -> Bindings.replace ranges binding (match Bindings.find_opt ranges binding with Some had -> hull had r | None -> r)
    | None -> Bindings.replace spoiled binding ()
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Declare (_, declarators)) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern with
              | Leaf (To_name (_, Local { binding; _ }, _)) -> (
                  count declared binding;
                  match d.init with Some value -> wrote binding value | None -> Bindings.replace spoiled binding ())
              | _ -> ())
            declarators
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> count bound_by_patterns binding
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ }) ->
          if operator = Set then wrote binding value else Bindings.replace spoiled binding ()
      | Tree_nodes.An_expression (Update { target = To_name (_, Local { binding; _ }, _); _ }) -> Bindings.replace spoiled binding ()
      | _ -> ())
    statements;
  Bindings.filter_map_inplace
    (fun binding r ->
      let once = Bindings.find_opt declared binding = Some 1 && Bindings.find_opt bound_by_patterns binding = Some 1 in
      if once && not (Bindings.mem spoiled binding) then Some r else None)
    ranges;
  ranges

(* Where a proved range sits: a `+` or `-` (its Overflow trap), a
   compound `+=` or `-=` (Compound), a step (Stepped); each keyed by its
   node's offset, as its trap is. *)
type site = Sum | Compound | Step

(* What one walk found: each bounded local's range, and each site's
   proved range. *)
type t = { locals : range Bindings.t; sites : (int * site, range) Hashtbl.t }

(* A local's range, every value a read after its first write can see;
   None for a local with none. *)
let local_range t binding = Bindings.find_opt t.locals binding

let type_range (integer_type : Kava_integers.integer_type) =
  match integer_type with I32 -> { low = -2147483648; high = 2147483647 } | I64 -> { low = -safe; high = safe }

(* A binding's integer type, from its declaring name's shape. *)
let binding_integer_type (facts : Program_facts.t) binding =
  match Program_facts.Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some (Kava_types.Whole integer_type) -> Some integer_type
      | _ -> None)

(* An integer expression's range: a whole literal, a bounded local, a
   local's type's; any other, +-(2^53 - 1). *)
let expression_range facts locals (e : expression) =
  match literal_range e, e with
  | Some r, _ -> r
  | None, Name (_, Local { binding; _ }, _) -> (
      match Bindings.find_opt locals binding, binding_integer_type facts binding with
      | Some r, _ -> r
      | None, Some integer_type -> type_range integer_type
      | None, None -> type_range I64)
  | None, _ -> type_range I64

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

(* The range a loop's step leaves, where its test bounds it (the header's
   allow-list); None where it doesn't. *)
let step_range facts locals afar (loop : Stepped_loops.t) =
  let integer_test =
    match loop.test with
    | Binary { left; right; _ } -> Node_kinds.compared facts left right = Node_kinds.Compared Value_kind.I64
    | _ -> false
  in
  let own = not (Program_facts.Binding_table.mem facts.top_level loop.index) && not (Bindings.mem afar loop.index) in
  if not (integer_test && own) then None
  else
    let index = type_range (Option.value ~default:Kava_integers.I64 (binding_integer_type facts loop.index)) in
    let limit = expression_range facts locals loop.limit in
    match loop.bound, loop.direction with
    | Below, Up -> Some { low = index.low; high = limit.high }
    | At_most, Up -> Some { low = index.low; high = limit.high + 1 }
    | Above, Down -> Some { low = limit.low; high = index.high }
    | At_least, Down -> Some { low = limit.low - 1; high = index.high }
    | (Below | At_most), Down | (Above | At_least), Up -> None

(* The ranges of a program: one walk for the locals, one for the
   functions' writes, one for the loops. *)
let of_program (facts : Program_facts.t) (statements : statement list) : t =
  let locals = local_ranges statements in
  let afar = written_afar statements in
  let sites = Hashtbl.create 16 in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement s -> (
          match Stepped_loops.of_loop s with
          | Some loop -> (
              match step_site loop.step, step_range facts locals afar loop with
              | Some key, Some r -> Hashtbl.replace sites key r
              | _ -> ())
          | None -> ())
      | _ -> ())
    statements;
  { locals; sites }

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
