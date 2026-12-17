(* The ranges integers can take (the wasm design's 5.3): the one home of
   the facts that prove a check can't fire. Small_products asks it for its
   operands' ranges; Lower_traps.is_written asks it (and Small_products)
   whether a check is written at all.

   Today it holds the locals whose every write leaves a bounded range (a
   whole literal, or a conditional of two), moved here from Small_products,
   which read them first. It is the interim home of these facts: the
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

(* What one walk found: each bounded local's range. *)
type t = { locals : range Bindings.t }

let of_program (statements : statement list) : t = { locals = local_ranges statements }

(* A local's range, every value a read after its first write can see;
   None for a local with none. *)
let local_range t binding = Bindings.find_opt t.locals binding
