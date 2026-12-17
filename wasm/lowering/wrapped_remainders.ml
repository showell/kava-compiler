(* The remainder of a loop's index by a divisor the loop doesn't change,
   kept as a counter that wraps (strength reduction, as LLVM does Roc's
   `$j % nodes` in the rocco race): the one home of which `i % n` are so
   kept. of_program is the one entry; Lower writes what it says at three
   places (the loop's entry, its step and the `%`) and decides nothing.

   `i % n` is kept as a counter when all of these hold, an allow-list:
   1. the loop is a Stepped_loops loop (the one recognizer) stepping up by
      one, so i rises by exactly 1 a trip, at its step S, and nothing else
      in the trip writes it;
   2. the `%` is written in the trip's own code (its test, its update or
      its body), not inside a function declared there, whose calls the
      loop's steps don't follow;
   3. i is an i64 local whose range (Range_facts.local_range) starts at 0
      or above, so i % n = i % |n| at every trip and the counter is never
      negative. A number's index has no range (None) and is refused, as is
      an i32's: every integer is an i64 at run time, so the counter would
      be exact for an i32 too, but no program needs it yet;
   4. n is an i64 local (not a literal: V8 already turns a literal divisor
      into a multiply, and benchmark_races/focused/division.kava times
      `i % 7` as a division), never written by the trip's code (a for
      loop's init may write it: the counters are made after the init);
   5. i and n are each owned by their function (Range_facts.is_own_local,
      step_range's own test: no top-level binding, none written from
      afar), so no call in the trip can move either.

   What Lower writes for each loop and divisor, two i64 locals made where
   the loop is lowered (each lowering its own: an inlined copy's, a proved
   loop's fast and checked copies), never kept by the tree's node:
   - at the loop's entry, after a for loop's init and before the first
     test: m = |n|, which can't trap (|n| <= 2^53 - 1), and r = (m == 0 ?
     0 : i % m), a remainder that can't trap either;
   - right after S, after its own check: r = r + 1, then r = 0 where r ==
     m (a select);
   - at the `%`: its zero test exactly as before (n == 0 traps with the
     `%`'s message, at the `%`, only when the trip reaches it, recorded
     Checked, or Elided where Narrow_division.planned writes no test), then
     r. With m = 0 the counter just counts up with i and is never read.
   So no check is added or moved, and every answer is the `%`'s: at each
   trip r = i % m, true at the entry and kept by each step (i and r rise
   by 1 together, r wrapping to 0 at m). A `continue` in a for loop goes
   to its update, S, so r steps with i; in a while loop S is the body's
   last statement, which a `continue` skips, and r's step with it. *)

open Ast
module Nodes = Program_facts.Node_table

(* One counter: the loop's index, and the divisor's binding and a name of
   it (read at the loop's entry). *)
type counter = { index : expression; divisor : Binding.t; divisor_read : expression }

(* A loop statement, by its node, compared physically, as Node_table keys
   an expression. *)
module Loops = Hashtbl.Make (struct
  type t = statement
  let equal = ( == )
  let hash = Hashtbl.hash
end)

(* A loop's counters, and its step S, Stepped_loops' (the one home of S:
   Lower writes each counter's step after it). *)
type loop_counters = { step : expression; counters : counter list }

type t = {
  remainders : (expression * Binding.t) Nodes.t;  (* each kept `%`: its loop's step S, its divisor *)
  loops : loop_counters Loops.t;  (* each loop keeping a counter: its S and its counters *)
}

let none = { remainders = Nodes.create 1; loops = Loops.create 1 }

let same a b = Binding.compare a b = 0

let is_i64 facts binding : bool = Range_facts.binding_integer_type facts binding = Some Kava_integers.I64

(* Every `%` inside a function [statements] declare, at any depth. *)
let nested_remainders (statements : statement list) =
  let nested = Nodes.create 4 in
  let mark (f : _ function_shape) =
    Tree_nodes.iter (function Tree_nodes.An_expression (Binary { operator = Remainder; _ } as e) -> Nodes.replace nested e () | _ -> ()) f.statements
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Function_declaration { definition; _ }) -> mark definition
      | Tree_nodes.An_expression (Function g) -> mark g
      | _ -> ())
    statements;
  nested

(* Whether [statements] write [binding] (Local_writes, every kind). *)
let writes binding statements =
  let found = ref false in
  Local_writes.iter (fun b _ -> if same b binding then found := true) statements;
  !found

let of_program (facts : Program_facts.t) (ranges : Range_facts.t) (statements : statement list) : t =
  let t = { remainders = Nodes.create 8; loops = Loops.create 8 } in
  let index_kept (loop : Stepped_loops.t) =
    loop.direction = Up && is_i64 facts loop.index && Range_facts.is_own_local ranges loop.index
    && match Range_facts.local_range ranges loop.index with Some r -> r.low >= 0 | None -> false
  in
  let loop_met s (loop : Stepped_loops.t) =
    let nested = nested_remainders loop.walked in
    let divisor_kept n = is_i64 facts n && (not (same n loop.index)) && Range_facts.is_own_local ranges n && not (writes n loop.walked) in
    Tree_nodes.iter
      (function
        | Tree_nodes.An_expression (Binary { operator = Remainder; left; right = Name (_, Local { binding = n; _ }, _) as divisor_read; _ } as e)
          when Stepped_loops.is_index loop.index left && (not (Nodes.mem nested e)) && divisor_kept n ->
            Nodes.replace t.remainders e (loop.step, n);
            let counters = match Loops.find_opt t.loops s with Some l -> l.counters | None -> [] in
            if not (List.exists (fun (c : counter) -> same c.divisor n) counters) then
              Loops.replace t.loops s { step = loop.step; counters = { index = left; divisor = n; divisor_read } :: counters }
        | _ -> ())
      loop.walked
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement s -> (match Stepped_loops.of_loop s with Some loop when index_kept loop -> loop_met s loop | _ -> ())
      | _ -> ())
    statements;
  t

(* The counters the loop statement [s] keeps, with its step S; None for a
   loop that keeps none, or any other statement. *)
let loop_counters t (s : statement) = Loops.find_opt t.loops s

(* A kept `%`'s loop step and divisor; None for any other expression. *)
let kept t (e : expression) = Nodes.find_opt t.remainders e
