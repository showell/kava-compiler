(* The writes of locals: the one home of what writes a local binding, read
   by every proof that a local holds still or holds a range (Stepped_loops,
   Loop_spans, Range_facts). A proof that misses a write form is a silent
   wrong answer, so every reader takes its writes from here.

   A write is each place a local's value is set:

   - a declarator's own name, `let x = e` or `let x;` (Declared, with its
     initializer);
   - an assignment `x = e`, `x op= e` or `x ||= e` (Assigned);
   - a step `x++`, `++x`, `x--`, `--x` (Stepped);
   - any other pattern's name (Bound): a destructuring assignment's
     (`[x] = a`), a for-of head's, a destructuring declarator's, a
     patterned parameter's. Its value comes from outside the walk.

   A plain parameter's value comes from its call and is no write here; a
   reader that needs every value a parameter holds gives it its type's
   range. Tree_nodes visits a declarator's statement before its names as
   patterns, so a declarator's own name is met once, as Declared. *)

open Ast

type write =
  | Declared of expression option
  | Assigned of assignment_operator * expression
  | Stepped of step
  | Bound

(* Every node of [statements], each given to [each] (the reader's other
   questions, asked in the same walk), and every write of a local, given to
   [wrote] with its binding. *)
let iter ?(each = fun (_ : Tree_nodes.node) -> ()) (wrote : Binding.t -> write -> unit) (statements : statement list) =
  let declared_at = Hashtbl.create 16 in
  Tree_nodes.iter
    (fun node ->
      each node;
      match node with
      | Tree_nodes.A_statement (Declare (_, declarators)) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern with
              | Leaf (To_name (_, Local { binding; _ }, position)) ->
                  Hashtbl.replace declared_at position.offset ();
                  wrote binding (Declared d.init)
              | _ -> ())
            declarators
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, position))) ->
          if not (Hashtbl.mem declared_at position.offset) then wrote binding Bound
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ }) -> wrote binding (Assigned (operator, value))
      | Tree_nodes.An_expression (Update { target = To_name (_, Local { binding; _ }, _); step; _ }) -> wrote binding (Stepped step)
      | _ -> ())
    statements
