(* Products their operands bound (the wasm design's 5.3, small_products):
   the one home of the decision that a `*` of two integers needs no
   overflow check. Each operand is a whole literal, a top-level constant
   that is one, or a local every write of which is a whole literal or a
   conditional of two; when the four corners of the operands' ranges hold
   the product within its trap's integer type, the product is a plain
   i64.mul, exact and unable to trap, and Lower_traps records the trap
   Elided. Before, every i64 product converted both operands to doubles and
   tested the double product's size: in fib's addInto, `carry * BASE`
   (carry 0 or 1, BASE 10^7) paid that at every limb.

   Carried from the old js-to-wasm compiler (roc-js-interpreter's
   wasm/roc/LowerProducts.roc, small_products), which read the same three
   kinds of operand; there on bytecode, here on the typed tree, where a
   binding is its declaration's identity, so one walk of the whole program
   finds every write of every local, a closure's included.

   The top-level constants' rule: a top-level `const` whose initializer is a
   number literal, declared before the program's first statement that can
   run code (every statement before it a function declaration or a
   declaration of literals), holds that number at every read. Until
   Top_constants reads such constants as literals (reverted in c23c2cad, to
   retry), this module is that rule's one home. *)

open Ast

module Bindings = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

(* An integer range, both ends inside ±(2^53 - 1). *)
type range = { low : int; high : int }

(* What one walk found: each `*`'s range by its position's offset, for the
   products whose operands are both bounded. *)
type t = { products : (int, range) Hashtbl.t }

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

(* The product's range when it lies inside ±(2^53 - 1), from its corners;
   OCaml's 63-bit int holds each corner exactly once both sizes are tested. *)
let product_range a b =
  let fits x y = x = 0 || y = 0 || abs x <= safe / abs y in
  if fits a.low b.low && fits a.low b.high && fits a.high b.low && fits a.high b.high then
    let corners = [ a.low * b.low; a.low * b.high; a.high * b.low; a.high * b.high ] in
    Some { low = List.fold_left min max_int corners; high = List.fold_left max min_int corners }
  else None

(* The top-level constants of the rule above, each with its literal's range. *)
let top_constants (statements : statement list) =
  let found = Bindings.create 8 in
  let runs_no_code (d : declarator) = match d.init with None | Some (Number _ | Text _ | Boolean _) -> true | Some _ -> false in
  let rec walk = function
    | (Function_declaration _ | Empty) :: rest -> walk rest
    | Declare (kind, declarators) :: rest when List.for_all runs_no_code declarators ->
        if kind = Const then
          List.iter
            (fun (d : declarator) ->
              match d.pattern, Option.bind d.init literal_range with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some r -> Bindings.replace found binding r
              | _ -> ())
            declarators;
        walk rest
    | _ -> ()
  in
  walk statements;
  found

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

(* The products of a program whose operands are bounded: one walk. *)
let of_statements (statements : statement list) : t =
  let constants = top_constants statements in
  let locals = local_ranges statements in
  let operand (e : expression) =
    match e with
    | Name (_, Local { binding; _ }, _) -> (
        match Bindings.find_opt locals binding with Some r -> Some r | None -> Bindings.find_opt constants binding)
    | _ -> literal_range e
  in
  let products = Hashtbl.create 16 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator = Multiply; left; right; position; _ }) -> (
          match operand left, operand right with
          | Some a, Some b -> Option.iter (Hashtbl.replace products position.offset) (product_range a b)
          | _ -> ())
      | _ -> ())
    statements;
  { products }

(* Whether the `*` at [position] needs no check for [integer_type]: its
   operands bound it inside the type's range. *)
let is_small t (position : Lexer.source_position) (integer_type : Kava_integers.integer_type) =
  match Hashtbl.find_opt t.products position.offset with
  | Some r ->
      let bounds = Kava_integers.range integer_type in
      Float.of_int r.low >= bounds.low && Float.of_int r.high <= bounds.high
  | None -> false
