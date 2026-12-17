(* Products their operands bound (the wasm design's 5.3, small_products):
   the one home of the decision that a `*` of two integers needs no
   overflow check. Each operand is a whole literal or a binding every
   write of which is a whole literal or a conditional of two; when the four corners of the operands' ranges hold
   the product within its trap's integer type, the product is a plain
   i64.mul, exact and unable to trap, and Lower_traps records the trap
   Elided. Before, every i64 product converted both operands to doubles and
   tested the double product's size: in fib's addInto, `carry * BASE`
   (carry 0 or 1, BASE 10^7) paid that at every limb.

   Carried from the old js-to-wasm compiler (roc-js-interpreter's
   wasm/roc/LowerProducts.roc, small_products), which read whole literals,
   top-level constants written as one and locals written only by literals
   or selects of two; there on bytecode, here on the typed tree, where a
   binding is its declaration's identity, so one walk of the whole program
   finds every write of every local, a closure's included. Which locals
   are bounded, and their ranges, is Range_facts' (local_range).

   A top-level constant is such a binding too: declared once, by its
   literal. A read before a binding's first write sees wasm's 0 (a local's
   or a global's start), and 0 only shrinks a product, so the rule needs no
   order: the corners bound every value a read can see. *)

open Ast

(* What one walk found: each `*`'s range by its position's offset, for the
   products whose operands are both bounded. *)
type t = { products : (int, Range_facts.range) Hashtbl.t }

(* The product's range when it lies inside ±(2^53 - 1), from its corners;
   OCaml's 63-bit int holds each corner exactly once both sizes are tested. *)
let product_range (a : Range_facts.range) (b : Range_facts.range) : Range_facts.range option =
  let safe = Range_facts.safe in
  let fits x y = x = 0 || y = 0 || abs x <= safe / abs y in
  if fits a.low b.low && fits a.low b.high && fits a.high b.low && fits a.high b.high then
    let corners = [ a.low * b.low; a.low * b.high; a.high * b.low; a.high * b.high ] in
    Some { low = List.fold_left min max_int corners; high = List.fold_left max min_int corners }
  else None

(* The products of a program whose operands are bounded: one walk. *)
let of_statements (ranges : Range_facts.t) (statements : statement list) : t =
  let operand (e : expression) =
    match e with
    | Name (_, Local { binding; _ }, _) -> Range_facts.local_range ranges binding
    | _ -> Range_facts.literal_range e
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
let is_small t (position : Lexer.source_position) (integer_type : Kava_integers.integer_type) : bool =
  match Hashtbl.find_opt t.products position.offset with
  | Some r ->
      let bounds = Kava_integers.range integer_type in
      Float.of_int r.low >= bounds.low && Float.of_int r.high <= bounds.high
  | None -> false
