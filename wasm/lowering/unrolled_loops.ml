open Ast
module B = Program_facts.Binding_table

let most_items = 8
let most_nodes = 480

type plan = { name : Binding.t; items : expression list }

let loop_names (s : statement) : (Binding.t * Binding.t) option =
  match s with
  | For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = array; _ }, _); _ } -> Some (name, array)
  | _ -> None

type t = { plans : (Binding.t * plan) B.t }

let holds_a_refused_form (body : statement) : bool =
  let found = ref false in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Break _ | Continue _ | Return _ | Labelled _ | Function_declaration _) | Tree_nodes.An_expression (Function _) -> found := true
      | _ -> ())
    [ body ];
  !found

let holds_a_frees_fact frees (s : statement) (body : statement) : bool =
  match frees with
  | None -> false
  | Some ((escapes : Escapes.t), (liveness : Liveness.t), (passes : Pass_reset.t), (scalars : Scalar_sites.t)) ->
      let found = ref (Pass_reset.is_proved passes s) in
      let binding_answered b = if Scalar_sites.site_of_binding scalars b <> None then found := true in
      Tree_nodes.iter
        (function
          | Tree_nodes.An_expression e -> (
              if Escapes.site_index escapes e <> None then found := true;
              match e with Name (_, Local { binding; _ }, _) -> binding_answered binding | _ -> ())
          | Tree_nodes.A_write w -> if Escapes.write_site_index escapes w <> None then found := true
          | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> binding_answered binding
          | Tree_nodes.A_statement inner ->
              if Liveness.freeable_after liveness inner <> [] then found := true;
              (match inner with While _ | For _ | For_of _ -> if Pass_reset.is_proved passes inner then found := true | _ -> ())
          | _ -> ())
        [ body ];
      !found

let of_program ~(arrays : Constant_arrays.t) ~(inlining : Inlining.t) ~frees (statements : statement list) : t =
  let plans = B.create 8 and decided = B.create 8 and function_sizes = B.create 8 in
  let rec planned (s : statement) =
    match s, loop_names s, Constant_arrays.walked arrays s with
    | For_of { labels = []; body; _ }, Some (named, array), Some { name; items; _ } -> (
        match B.find_opt decided named with
        | Some answer -> answer
        | None ->
            let answer =
              if List.length items >= 1 && List.length items <= most_items
                 && (not (holds_a_refused_form body))
                 && (not (holds_a_frees_fact frees s body))
                 && List.length items * size [ body ] <= most_nodes
              then Some { name; items }
              else None
            in
            B.replace decided named answer;
            Option.iter (fun p -> B.replace plans named (array, p)) answer;
            answer)
    | _ -> None
  and size (statements : statement list) =
    let n = ref 0 in
    Tree_nodes.iter
      (function
        | Tree_nodes.A_pattern _ -> ()
        | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); _ } as call) -> (
            incr n;
            match Option.map fst (Inlining.copied_at inlining ~context:Inlining.Hot call) with
            | Some f -> n := !n + function_size binding f
            | None -> ())
        | Tree_nodes.An_expression _ -> incr n
        | Tree_nodes.A_statement (For_of { body; _ } as s) -> (
            incr n;
            match planned s with
            | Some p -> n := !n + ((List.length p.items - 1) * size [ body ])
            | None -> ())
        | Tree_nodes.A_statement _ | Tree_nodes.A_write _ -> incr n)
      statements;
    !n
  and function_size binding (f : Program_facts.top_function) =
    match B.find_opt function_sizes binding with
    | Some n -> n
    | None -> let n = size f.definition.statements in B.replace function_sizes binding n; n
  in
  Tree_nodes.iter (function Tree_nodes.A_statement (For_of _ as s) -> ignore (planned s) | _ -> ()) statements;
  { plans }

let plan t (s : statement) =
  match loop_names s with
  | Some (name, array) -> (
      match B.find_opt t.plans name with
      | Some (planned_array, p) when Binding.compare planned_array array = 0 -> Some p
      | Some _ | None -> None)
  | None -> None
