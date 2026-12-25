open Ast
module B = Program_facts.Binding_table
module Nodes = Program_facts.Node_table

type limits = { bound : int; largest_hot : int; growth : int; largest_plan : int }

type memory = {
  flat_receivers : expression -> bool;
  flat_literals : expression -> bool;
  owning_functions : string list;
  proved_loops : statement -> bool;
  start_locals : Binding.t -> bool;
  replaced_bindings : Binding.t -> bool;
}

type verdict = Inlinable | Recursive | Owns_a_site | Holds_a_proved_loop

let verdict_text = function
  | Inlinable -> "inlinable"
  | Recursive -> "recursive"
  | Owns_a_site -> "owns an allocation site"
  | Holds_a_proved_loop -> "holds a proved loop"

type context = Cold | Hot

let context_text = function Cold -> "Cold" | Hot -> "Hot"

type reason = Barred of verdict | Over_budget | Over_cap | Too_big

type decision = Copied of context | Called of reason

type exit = Falls_through | Block

type argument = Fresh | Aliased of Binding.t | Constant of expression

type copy = { callee : Program_facts.top_function; exit : exit; written : bool array }

type site = { call : expression; callee : int; depth : int; position : Source_position.t }

type t = {
  facts : Program_facts.t;
  memory : memory;
  graph : Call_graph.t;
  verdicts : verdict array;
  copies : copy option array;
  sites : site list array;
  cold : decision Nodes.t;
  hot : decision Nodes.t;
  sizes : int array array;
  standalone : context array;
}

let context_index = function Cold -> 0 | Hot -> 1

let counted_size ~(is_flat : expression -> bool) statements =
  let n = ref 0 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression e when is_flat e -> ()
      | Tree_nodes.An_expression _ | Tree_nodes.A_statement _ -> incr n
      | Tree_nodes.A_write _ -> incr n
      | Tree_nodes.A_pattern _ -> ())
    statements;
  !n

let own_size (memory : memory) =
  counted_size ~is_flat:(function Member { receiver; _ } -> memory.flat_receivers receiver | Object_lit _ as e -> memory.flat_literals e | _ -> false)

let source_size = counted_size ~is_flat:(fun _ -> false)

let holds_a_proved_loop (memory : memory) statements : bool =
  let found = ref false in
  Tree_nodes.iter (function Tree_nodes.A_statement s when memory.proved_loops s -> found := true | _ -> ()) statements;
  !found

let written_bindings statements =
  let written = B.create 8 in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_write (Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ }) ->
          B.replace written binding ()
      | _ -> ())
    statements;
  written

let exit_shape (f : Program_facts.top_function) =
  let d = f.definition in
  let returns = ref 0 in
  Tree_nodes.iter (function Tree_nodes.A_statement (Return _) -> incr returns | _ -> ()) d.statements;
  let last_returns : bool = match List.rev d.statements with Return _ :: _ -> true | _ -> false in
  let is_void : bool = match f.signature with Some { result = Value _; _ } -> false | _ -> true in
  if (!returns = 0 && is_void) || (!returns = 1 && last_returns) then Falls_through else Block

let body_sites (facts : Program_facts.t) (graph : Call_graph.t) (statements : statement list) =
  let nested = Nodes.create 8 and depth = Nodes.create 16 in
  let inside (f : _ function_shape) = Tree_nodes.iter (function Tree_nodes.An_expression e -> Nodes.replace nested e () | _ -> ()) f.statements in
  let repeated parts =
    Tree_nodes.iter
      (function Tree_nodes.An_expression (Call _ as c) -> Nodes.replace depth c (1 + Option.value ~default:0 (Nodes.find_opt depth c)) | _ -> ())
      parts
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Function_declaration { definition; _ }) -> inside definition
      | Tree_nodes.An_expression (Function g) -> inside g
      | Tree_nodes.A_statement (For { test; update; body; _ }) ->
          repeated [ body ];
          Option.iter (fun e -> repeated [ Expression e ]) test;
          Option.iter (fun (u : loop_update) -> repeated [ (match u with Stepped_by w -> Effect w | Evaluated e -> Expression e) ]) update
      | Tree_nodes.A_statement (While { test; body; _ }) -> repeated [ Expression test; body ]
      | Tree_nodes.A_statement (For_of { body; _ }) -> repeated [ body ]
      | _ -> ())
    statements;
  let found = ref [] in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); position; _ } as call) when not (Nodes.mem nested call) -> (
          match B.find_opt facts.functions binding with
          | Some _ -> found := { call; callee = Option.get (Call_graph.unit_of_binding graph binding); depth = Option.value ~default:0 (Nodes.find_opt depth call); position } :: !found
          | None -> ())
      | _ -> ())
    statements;
  List.rev !found

let decided (facts : Program_facts.t) (program : program) ~(limits : limits) ~(memory : memory) : t =
  let { bound; largest_hot; growth; largest_plan } = limits in
  let graph = Call_graph.of_program facts program in
  let count = Array.length graph.names in
  let functions = Array.of_list facts.function_order in
  let body u = if u = Call_graph.start_unit then program.statements else functions.(u - 1).definition.statements in
  let owners = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace owners name ()) memory.owning_functions;
  let verdicts = Array.make count Recursive and copies = Array.make count None in
  let sites = Array.init count (fun u -> body_sites facts graph (body u)) in
  let cold = Nodes.create 64 and hot = Nodes.create 64 in
  let sizes = [| Array.make count 0; Array.make count 0 |] in
  let hot_calls = [| Array.make count []; Array.make count [] |] in
  let listed = Array.make count false in
  let plan_size c context = sizes.(context_index context).(c) in
  Array.iter
    (fun u ->
      if u <> Call_graph.start_unit then begin
        let f = functions.(u - 1) in
        let d = f.definition in
        verdicts.(u) <-
          (if graph.recursive_by_unit.(u) then Recursive
           else if Hashtbl.mem owners d.name then Owns_a_site
           else if holds_a_proved_loop memory d.statements then Holds_a_proved_loop
           else Inlinable);
        if verdicts.(u) = Inlinable then begin
          let written_set = written_bindings d.statements in
          let written = Array.of_list (Long_lists.mapi (fun i _ -> B.mem written_set (Binding.nth d.base i)) (Ast.parameter_bindings d.parameters)) in
          copies.(u) <- Some { callee = f; exit = exit_shape f; written }
        end
      end;
      let own = own_size memory (body u) in
      let small context (s : site) =
        if verdicts.(s.callee) <> Inlinable || s.callee = Call_graph.start_unit then Some (Called (Barred verdicts.(s.callee)))
        else if plan_size s.callee context <= bound then Some (Copied context)
        else if context = Cold || plan_size s.callee Hot > largest_hot then Some (Called Too_big)
        else None
      in
      let candidates = ref [] in
      List.iter
        (fun (s : site) ->
          if s.depth > 0 then (
            match small Hot s with
            | Some decision -> Nodes.replace cold s.call decision; Nodes.replace hot s.call decision
            | None -> candidates := s :: !candidates)
          else begin
            Nodes.replace cold s.call (Option.get (small Cold s));
            match small Hot s with Some decision -> Nodes.replace hot s.call decision | None -> candidates := s :: !candidates
          end)
        sites.(u);
      let copied_size table =
        List.fold_left
          (fun n (s : site) -> match Nodes.find_opt table s.call with Some (Copied c) -> n + plan_size s.callee c | _ -> n)
          own sites.(u)
      in
      let with_small = copied_size hot in
      let budget = ref (max largest_hot (growth * with_small)) and planned = ref with_small in
      let ordered =
        List.stable_sort
          (fun (a : site) (b : site) ->
            compare (b.depth > 0, b.depth, - plan_size b.callee Hot, - b.position.offset) (a.depth > 0, a.depth, - plan_size a.callee Hot, - a.position.offset))
          !candidates
      in
      List.iter
        (fun (s : site) ->
          let n = plan_size s.callee Hot in
          let decision =
            if n > !budget then Called Over_budget
            else if !planned + n > largest_plan then Called Over_cap
            else (budget := !budget - n; planned := !planned + n; Copied Hot)
          in
          Nodes.replace hot s.call decision;
          if s.depth > 0 then Nodes.replace cold s.call decision)
        ordered;
      List.iter
        (fun context ->
          let table = if context = Cold then cold else hot in
          sizes.(context_index context).(u) <- copied_size table;
          let calls = ref [] in
          let add c = if not listed.(c) then begin listed.(c) <- true; calls := c :: !calls end in
          List.iter
            (fun (s : site) ->
              match Nodes.find_opt table s.call with
              | Some (Copied c) -> List.iter add hot_calls.(context_index c).(s.callee)
              | Some (Called _) -> if context = Hot || s.depth > 0 then add s.callee
              | None -> ())
            sites.(u);
          List.iter (fun c -> listed.(c) <- false) !calls;
          hot_calls.(context_index context).(u) <- !calls)
        [ Cold; Hot ])
    graph.callee_first;
  let standalone = Array.make count Cold and called_hot = Array.make count false in
  List.iter
    (fun u ->
      if u <> Call_graph.start_unit && (graph.recursive_by_unit.(u) || called_hot.(u)) then standalone.(u) <- Hot;
      List.iter (fun c -> called_hot.(c) <- true) hot_calls.(context_index standalone.(u)).(u))
    (List.rev (Array.to_list graph.callee_first));
  { facts; memory; graph; verdicts; copies; sites; cold; hot; sizes; standalone }

let reason_text = function Barred v -> verdict_text v | Over_budget -> "budget" | Over_cap -> "plan cap" | Too_big -> "size"

let verdict_lines t =
  List.init (Array.length t.verdicts - 1) (fun i ->
      let u = i + 1 in
      Printf.sprintf "%s: %s (cold %d, hot %d nodes)" (Call_graph.name t.graph u) (verdict_text t.verdicts.(u)) t.sizes.(0).(u) t.sizes.(1).(u))

let plan_lines t =
  let line u context =
    let table = if context = Cold then t.cold else t.hot in
    let site (s : site) =
      Printf.sprintf "%s@%d:%d %s" (Call_graph.name t.graph s.callee) s.position.line s.position.column
        (match Nodes.find_opt table s.call with
         | Some (Copied c) -> "copy " ^ context_text c
         | Some (Called r) -> "call (" ^ reason_text r ^ ")"
         | None -> "?")
    in
    Printf.sprintf "%s/%s%s: %s" (Call_graph.name t.graph u) (context_text context)
      (if t.standalone.(u) = context then " (lowered)" else "")
      (String.concat ", " (Long_lists.map site t.sites.(u)))
  in
  Long_lists.concat_map (fun u -> if u = Call_graph.start_unit then [ line u Cold ] else [ line u Cold; line u Hot ]) (List.init (Array.length t.verdicts) Fun.id)

let call_graph t = t.graph

let standalone_of_order t order =
  let u = order + 1 in
  if u < 1 || u >= Array.length t.standalone then invalid_arg "Inlining.standalone_of_order: no top-level function at that order" else t.standalone.(u)

let copied_at t ~context (call : expression) =
  match Nodes.find_opt (if context = Cold then t.cold else t.hot) call, call with
  | Some (Copied c), Call { callee = Name (_, Local { binding; _ }, _); _ } ->
      Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> Option.map (fun (copy : copy) -> (copy.callee, c)) t.copies.(u))
  | _ -> None

type plan = { copy : copy; context : context; arguments : argument list }

let is_target_local t ~in_start binding : bool =
  (not (B.mem t.facts.top_level binding)) || (in_start && t.memory.start_locals binding)

let is_replaced t binding : bool = t.memory.replaced_bindings binding

let plan t ~context ~in_start ~(read_literal : Binding.t -> expression option) ~(call : expression) binding (arguments : element list) =
  match copied_at t ~context call, Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> t.copies.(u)) with
  | None, _ | _, None -> None
  | Some (_, copy_context), Some copy ->
      let kinds = Array.of_list (Program_facts.parameter_kinds copy.callee) in
      let is_aliasable i b : bool =
        i < Array.length kinds
        && kinds.(i) <> None
        && (match Program_facts.binding_kind t.facts b, kinds.(i) with Some k, Some kind -> Value_kind.equal k kind | _ -> false)
        && is_target_local t ~in_start b
        && (not (is_replaced t b))
        && read_literal b = None
      in
      let rec planned i = function
        | [] -> []
        | (argument : element) :: later ->
            let a =
              match argument with
              | Single ((Number _ | Boolean _ | Text _) as literal) when i < Array.length copy.written && not copy.written.(i) -> Constant literal
              | Single (Name (_, Local { binding = b; _ }, _)) when i < Array.length copy.written && not copy.written.(i) && read_literal b <> None ->
                  Constant (Option.get (read_literal b))
              | Single (Name (_, Local { binding = b; _ }, _)) when i < Array.length copy.written && not copy.written.(i) && is_aliasable i b ->
                  let later_writes = written_bindings (Long_lists.map (fun (e : element) -> match e with Single x | Spread (x, _) -> Expression x) later) in
                  if B.mem later_writes b then Fresh else Aliased b
              | _ -> Fresh
            in
            a :: planned (i + 1) later
      in
      Some { copy; context = copy_context; arguments = planned 0 arguments }
