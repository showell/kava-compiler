open Ast
module B = Program_facts.Binding_table

type walk = { name : Binding.t; array : Binding.t; items : expression list }

type t = { items : expression list B.t; walks : walk B.t }

let is_integer_array facts binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Array (Kava_types.Whole _)) -> true | _ -> false

let is_whole_literal (e : expression) : bool = match e with Number (f, _, _) -> Float.is_integer f | _ -> false

let literal_items (init : expression option) =
  match init with
  | Some (Array_lit (elements, _)) ->
      let items = List.filter_map (function Single e when is_whole_literal e -> Some e | _ -> None) elements in
      if List.length items = List.length elements then Some items else None
  | _ -> None

let captures (facts : Program_facts.t) (captured : Binding.t -> unit) statements =
  let mark (body : statement list) =
    Tree_nodes.iter (function Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> captured binding | _ -> ()) body
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Function g) -> mark g.statements
      | Tree_nodes.A_statement (Function_declaration { definition; slot = Local { binding; _ } }) when not (B.mem facts.functions binding) -> mark definition.statements
      | Tree_nodes.A_statement (Function_declaration { definition; slot = Global _ | Undeclared | Unresolved }) -> mark definition.statements
      | _ -> ())
    statements

let of_program (facts : Program_facts.t) (graph : Call_graph.t) (statements : statement list) : t =
  let roots = B.create 16 and writes = B.create 64 in
  Local_writes.iter (fun b _ -> B.replace writes b (1 + Option.value ~default:0 (B.find_opt writes b))) statements;
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement ((Declare _ | Declare_owned _) as declaring) -> let declarators = Ast.declarators declaring in
          List.iter
            (fun (d : declarator) ->
              match d.pattern, literal_items (Option.map Ast.value_expression d.init) with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some items
                when is_integer_array facts binding && (not (B.mem facts.top_level binding)) && B.find_opt writes binding = Some 1 ->
                  B.replace roots binding items
              | _ -> ())
            declarators
      | _ -> ())
    statements;
  let parameters = B.create 16 in
  B.iter
    (fun f_binding (_, (f : Program_facts.top_function)) ->
      match Call_graph.directly_called graph f_binding with
      | Some direct ->
          List.iteri
            (fun i _ ->
              let p = Binding.nth f.definition.base i in
              if (not direct.written.(i)) && is_integer_array facts p then B.replace parameters p (f_binding, i))
            (Ast.parameter_bindings f.definition.parameters)
      | None -> ())
    facts.functions;
  let is_candidate b : bool = B.mem roots b || B.mem parameters b in
  let allowed = B.create 16 and namings = B.create 16 and passes = ref [] in
  let candidate_name (e : expression) = match e with Name (_, Local { binding; _ }, _) when is_candidate binding -> Some binding | _ -> None in
  let allow (e : expression) = Option.iter (Program_facts.count_one allowed) (candidate_name e) in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (For_of { iterable; _ }) -> allow iterable
      | Tree_nodes.An_expression (Index { receiver; _ }) -> allow receiver
      | Tree_nodes.An_expression (Member { receiver; key = "length"; _ }) -> allow receiver
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding = g; _ }, _); arguments; _ }) when Call_graph.directly_called graph g <> None -> let arguments = Ast.argument_elements arguments in
          List.iteri
            (fun i (argument : element) ->
              match argument with
              | Single a -> (
                  match candidate_name a with
                  | Some b -> Program_facts.count_one allowed b; passes := (b, g, i) :: !passes
                  | None -> ())
              | Spread _ -> ())
            arguments
      | Tree_nodes.An_expression e -> Option.iter (Program_facts.count_one namings) (candidate_name e)
      | _ -> ())
    statements;
  let dropped = B.create 16 in
  B.iter (fun b count -> if B.find_opt allowed b <> Some count then B.replace dropped b ()) namings;
  captures facts (fun b -> if is_candidate b then B.replace dropped b ()) statements;
  B.iter
    (fun p (g, i) ->
      match Call_graph.directly_called graph g with
      | Some direct ->
          List.iter
            (fun arguments ->
              match List.nth_opt arguments i with
              | Some a when candidate_name a <> None -> ()
              | _ -> B.replace dropped p ())
            direct.arguments
      | None -> B.replace dropped p ())
    parameters;
  let nth_parameter g i =
    let found = ref None in
    B.iter (fun p (g', i') -> if Binding.compare g g' = 0 && i = i' then found := Some p) parameters;
    !found
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i with
        | Some p ->
            if B.mem dropped p && not (B.mem dropped b) then (B.replace dropped b (); changed := true);
            if B.mem dropped b && not (B.mem dropped p) then (B.replace dropped p (); changed := true)
        | None -> if not (B.mem dropped b) then (B.replace dropped b (); changed := true))
      !passes
  done;
  let items = B.create 16 in
  B.iter (fun b list -> if not (B.mem dropped b) then B.replace items b list) roots;
  let conflicted = B.create 8 in
  let same (a : expression list) (b : expression list) : bool =
    List.length a = List.length b && List.for_all2 (fun (x : expression) (y : expression) -> match x, y with Number (m, _, _), Number (n, _, _) -> m = n | _ -> false) a b
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i, B.find_opt items b with
        | Some p, Some given when not (B.mem dropped p || B.mem conflicted p) -> (
            match B.find_opt items p with
            | None -> B.replace items p given; changed := true
            | Some had when same had given -> ()
            | Some _ -> B.remove items p; B.replace conflicted p (); changed := true)
        | _ -> ())
      !passes
  done;
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i with
        | Some p when B.mem items p && not (B.mem items b) -> B.remove items p; changed := true
        | _ -> ())
      !passes
  done;
  let walks = B.create 8 in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = a; _ }, _); _ })
        when B.find_opt writes name = Some 1 -> (
          match B.find_opt items a with Some list -> B.replace walks name { name; array = a; items = list } | None -> ())
      | _ -> ())
    statements;
  { items; walks }

let items t binding = B.find_opt t.items binding

let walked t (s : statement) =
  match s with
  | For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = a; _ }, _); _ } -> (
      match B.find_opt t.walks name with
      | Some walk when Binding.compare walk.array a = 0 -> Some walk
      | Some _ | None -> None)
  | _ -> None
