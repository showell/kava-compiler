open Ast

type write =
  | Declared of expression option
  | Assigned of assignment_operator * expression
  | Stepped of Operators.step
  | Bound

let is_same_leaf (one : pattern) (other : pattern) : bool =
  one == other
  ||
  match (one, other) with
  | Leaf (To_name (_, Local { binding = a; _ }, at)), Leaf (To_name (_, Local { binding = b; _ }, place)) -> Binding.compare a b = 0 && at = place
  | _ -> false

let iter ?(each = fun (_ : Tree_nodes.node) -> ()) (wrote : Binding.t -> write -> unit) (statements : statement list) =
  let declared = ref [] in
  let rec removed_once leaf = function
    | [] -> None
    | first :: rest -> if is_same_leaf first leaf then Some rest else Option.map (fun kept -> first :: kept) (removed_once leaf rest)
  in
  Tree_nodes.iter
    (fun node ->
      each node;
      match node with
      | Tree_nodes.A_statement ((Declare _ | Declare_owned _) as declaring) -> let declarators = Ast.declarators declaring in
          List.iter
            (fun (d : declarator) ->
              match d.pattern with
              | Leaf (To_name (_, Local { binding; _ }, _)) as leaf ->
                  declared := leaf :: !declared;
                  wrote binding (Declared (Option.map Ast.value_expression d.init))
              | _ -> ())
            declarators
      | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _)) as leaf) -> (
          match removed_once leaf !declared with Some rest -> declared := rest | None -> wrote binding Bound)
      | Tree_nodes.A_write (Assign { target = To_name (_, Local { binding; _ }, _); operator; value = Plain_value value | Handed_value value; _ }) -> wrote binding (Assigned (operator, value))
      | Tree_nodes.A_write (Update { target = To_name (_, Local { binding; _ }, _); step; _ }) -> wrote binding (Stepped step)
      | _ -> ())
    statements
