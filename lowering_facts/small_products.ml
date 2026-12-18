open Ast

type t = { products : (int, Range_facts.range) Hashtbl.t }

let product_range (a : Range_facts.range) (b : Range_facts.range) : Range_facts.range option =
  let safe = Range_facts.safe in
  let fits x y = x = 0 || y = 0 || abs x <= safe / abs y in
  if fits a.low b.low && fits a.low b.high && fits a.high b.low && fits a.high b.high then
    let corners = [ a.low * b.low; a.low * b.high; a.high * b.low; a.high * b.high ] in
    Some { low = List.fold_left min max_int corners; high = List.fold_left max min_int corners }
  else None

let of_statements (ranges : Range_facts.t) (statements : statement list) : t =
  let operand = Range_facts.expression_range ranges in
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

let is_small t (position : Lexer.source_position) (integer_type : Kava_integers.integer_type) : bool =
  match Hashtbl.find_opt t.products position.offset with
  | Some r ->
      let bounds = Kava_integers.range integer_type in
      Float.of_int r.low >= bounds.low && Float.of_int r.high <= bounds.high
  | None -> false
