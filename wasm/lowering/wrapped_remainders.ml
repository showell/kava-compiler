open Ast
module Nodes = Program_facts.Node_table

type counter = { index : expression; divisor : Binding.t; divisor_read : expression }

module Loops = Hashtbl.Make (struct
  type t = statement
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type loop_counters = { step : expression; counters : counter list }

type t = {
  remainders : (expression * Binding.t) Nodes.t;
  loops : loop_counters Loops.t;
}

let none = { remainders = Nodes.create 1; loops = Loops.create 1 }

let same a b = Binding.compare a b = 0

let is_i64 facts binding : bool = Range_facts.binding_integer_type facts binding = Some Kava_integers.I64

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

let loop_counters t (s : statement) = Loops.find_opt t.loops s

let kept t (e : expression) = Nodes.find_opt t.remainders e
