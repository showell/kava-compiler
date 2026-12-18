(* The inliner (the wasm design's W9; moved to lowering_facts/ by the x86
   design's X0): which calls of top-level functions a lowering writes as a
   copy of the callee's body instead of a call, decided per call site. One
   algorithm over prepared inputs, one entry (decided); wasm's
   Lower.inlined_call is the rewrite, and its Call arms ask plan. Two
   inputs are the backend's own: its [limits] (the sizes below), and its
   [memory], what its memory facts answer (wasm's Wasm_inlining builds
   both from its Escapes, Pass_reset, Scalar_sites and Value_records; a
   backend that frees nothing answers no to every question).

   The prepared inputs, each made once:
   - the call graph and its SCCs, callee first (Call_graph);
   - each body's call sites, each with its loop depth in that body (how
     many for, while, do-while and for-of loops hold it; a call inside a
     function the body declares is no site of it);
   - each body's own size: its statement and expression nodes (but the
     field reads and record literals the backend's memory facts make free,
     own_size);
   - what a body holds: a function that owns a site the backend frees, or
     holds a loop the backend hands its passes' heap back in, is refused (a
     copy has no place for those frees; wasm's Lower asserts that each such
     fact answers nothing inside a copy);
   - which parameters the body assigns or steps;
   - each binding's kind (Program_facts), which bindings are locals of the
     target's (not top-level, or one `_start` keeps as its own,
     memory.start_locals), and which the backend's scalar replacement
     replaces.

   CONTEXTS. A body is lowered Hot (it runs many times: every site in it
   is hot) or Cold (only its loop sites are hot, depth 1 or more). A copy is
   Hot when its site is hot, else Cold. A function's own body is Hot when
   it is recursive (each recursion is a pass) or when some lowered body
   (another function's own, or a copy inside one) still calls it at a hot
   site; else Cold. So each function has two plans, Cold and Hot, each
   giving every call site of its body a decision: copied (in the copy's
   context) or called, with the reason. A decision is keyed by the context
   and the call node (physically), never by the node alone.

   THE DECISION, callee first, each function's two plans together. A callee
   is inlinable when it is in no cycle of calls and its body owns no site
   and holds no proved loop (verdict_text names why not). Then, a callee's
   size being its plan's in the copy's context (own_size plus its copies):
   - a cold site (depth 0, Cold plan): copied when the callee's Cold size is
     at most [bound], the small tier;
   - a hot site whose callee's Hot size is at most [bound]: copied;
   - a hot site whose callee's Hot size is at most [largest_hot]: copied
     while the function's growth budget lasts, else called (budget);
   - anything larger: called (size).
   Loop sites are hot in both plans and decided once, shared, so a loop's
   copies never depend on the context (Unrolled_loops counts them so). The
   budget: the copies past the small tier may add at most max(largest_hot,
   [growth] x the Hot plan's size with its small copies), and none is taken that
   would carry the Hot plan past [largest_plan] (the cap bounds what the
   budget adds; small copies, the tier every inlined callee had before
   sites were decided, are not capped, and a Cold plan holds no copy past
   the small tier but its loop sites', which the Hot plan's cap counted). It is spent in one pass, loop sites first, deepest first,
   then the smaller callee, then the earlier site; what is left goes to the
   Hot plan's straight sites in the same order. Each site's copy is then
   planned here, the plan the lowering obeys: each argument Fresh
   (its value into a new local) or Aliased (the parameter reads the
   caller's local itself: the argument is the name of a target's local of the
   parameter's kind, not a replaced object's and not a parameter the
   enclosing copy reads as a constant, the body never writes that
   parameter, and no later argument writes that local, which the copy
   would otherwise see), or
   Constant (a number, boolean or string literal, or a name read as one,
   Constant_bindings', for a parameter the body never writes: each read
   of the parameter is the literal, one const, with no local); and
   the copy's exit, Falls_through when its one `return` is its last
   top-level statement or it is void with none, else Block.

   The numbers are each backend's, the budget's growth factor among them
   (wasm's are Wasm_inlining.limits, with their reasons).

   Every function is still lowered as itself too, so indexes, exports and
   the facts keyed by function stay as they are; dropping a function no
   call reaches any more is a later step. *)

open Ast
module B = Program_facts.Binding_table
module Nodes = Program_facts.Node_table

(* A backend's sizes, in nodes (the header's [bound], [largest_hot],
   [growth] and [largest_plan]): the small tier, a callee this size or less
   copied at any site; the largest callee copied at a hot site; how many
   times its Hot plan's size a function's copies past the small tier may
   add; and the largest a Hot plan may grow to by those copies. *)
type limits = { bound : int; largest_hot : int; growth : int; largest_plan : int }

(* What a backend's memory facts answer the inliner: which field reads
   ([flat_receivers], by a read's receiver) and record literals
   ([flat_literals]) cost no node of their own; which functions own an
   allocation site or an owner (refused, Owns_a_site: their frees have no
   place in a copy); which loops hand their passes' heap back
   ([proved_loops]: refused, Holds_a_proved_loop); which top-level
   bindings `_start` keeps as its own locals ([start_locals]); and which
   bindings scalar replacement replaces ([replaced_bindings]). *)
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

(* Why a site stays a call. *)
type reason = Barred of verdict | Over_budget | Over_cap | Too_big

type decision = Copied of context | Called of reason

type exit = Falls_through | Block

type argument = Fresh | Aliased of Binding.t | Constant of expression

(* A function's copy, where it is inlined: itself, its exit, and which of
   its parameters its body writes. *)
type copy = { callee : Program_facts.top_function; exit : exit; written : bool array }

(* A call site of a body: the call, its callee's unit, how many loops of the
   body hold it, and its place. *)
type site = { call : expression; callee : int; depth : int; position : Lexer.source_position }

type t = {
  facts : Program_facts.t;
  memory : memory;
  graph : Call_graph.t;
  verdicts : verdict array;  (* by unit; `_start`'s is Recursive's never-asked stand-in *)
  copies : copy option array;  (* by unit: Some for each inlinable function *)
  sites : site list array;  (* by unit: its body's sites, in Tree_nodes' order *)
  cold : decision Nodes.t;  (* each site's decision in its function's Cold plan *)
  hot : decision Nodes.t;  (* each site's decision in its function's Hot plan *)
  sizes : int array array;  (* [| Cold sizes; Hot sizes |], by unit: own_size plus the plan's copies *)
  standalone : context array;  (* by unit: the context its own body is lowered in *)
}

let context_index = function Cold -> 0 | Hot -> 1

(* A body's own size: its statements and expressions, each one, but for
   what value records (the backend's memory facts) make free: a field read of a flat
   form is the receiver's one local read (the receiver is counted, the read
   is not), and a flat record literal is its fields' values (they are
   counted, the literal is not). So a record's code is measured as the
   same code over scalars is. *)
let own_size (memory : memory) statements =
  let n = ref 0 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Member { receiver; _ }) when memory.flat_receivers receiver -> ()
      | Tree_nodes.An_expression (Object_lit _ as e) when memory.flat_literals e -> ()
      | Tree_nodes.An_expression _ | Tree_nodes.A_statement _ -> incr n
      | Tree_nodes.A_pattern _ -> ())
    statements;
  !n

let holds_a_proved_loop (memory : memory) statements : bool =
  let found = ref false in
  Tree_nodes.iter (function Tree_nodes.A_statement s when memory.proved_loops s -> found := true | _ -> ()) statements;
  !found

(* The bindings [statements] assign or step. *)
let written_bindings statements =
  let written = B.create 8 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ }) ->
          B.replace written binding ()
      | _ -> ())
    statements;
  written

(* Falls_through when the callee is void with no `return`, or its one
   `return` is its last top-level statement; Block otherwise. A valued
   function with no `return` gets Block (its falling end Unreachable, as
   finished writes it), never Falls_through, which would leave no value;
   it is never met: kava refuses it first ("`f` can reach its end, which
   gives `undefined`, and its result is i64: end each way with a
   `return`"). *)
let exit_shape (f : Program_facts.top_function) =
  let d = f.definition in
  let returns = ref 0 in
  Tree_nodes.iter (function Tree_nodes.A_statement (Return _) -> incr returns | _ -> ()) d.statements;
  let last_returns : bool = match List.rev d.statements with Return _ :: _ -> true | _ -> false in
  let is_void : bool = match f.signature with Some { result = Value _; _ } -> false | _ -> true in
  if (!returns = 0 && is_void) || (!returns = 1 && last_returns) then Falls_through else Block

(* [statements]' call sites of top-level functions, each with its loop
   depth, in Tree_nodes' order; none inside a function they declare. *)
let body_sites (facts : Program_facts.t) (graph : Call_graph.t) (statements : statement list) =
  let nested = Nodes.create 8 and depth = Nodes.create 16 in
  let inside (f : _ function_shape) = Tree_nodes.iter (function Tree_nodes.An_expression e -> Nodes.replace nested e () | _ -> ()) f.statements in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Function_declaration { definition; _ }) -> inside definition
      | Tree_nodes.An_expression (Function g) -> inside g
      | Tree_nodes.A_statement ((For _ | While _ | For_of _) as loop) ->
          Tree_nodes.iter
            (function
              | Tree_nodes.An_expression (Call _ as c) -> Nodes.replace depth c (1 + Option.value ~default:0 (Nodes.find_opt depth c))
              | _ -> ())
            [ loop ]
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
  (* Each plan's calls still made at a hot site, through its copies, each
     callee once: [listed] marks the ones in the list being built, cleared
     after it (a List.mem there cost n^2 on a body calling n functions,
     q246). *)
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
          let written = Array.of_list (Long_lists.mapi (fun i _ -> B.mem written_set (Binding.nth d.base i)) d.parameters.names) in
          copies.(u) <- Some { callee = f; exit = exit_shape f; written }
        end
      end;
      (* The two plans: each site's decision, small tier first. *)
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
  (* Each body's own context, callers first: Hot when recursive, or when a
     body already lowered (with its copies) calls it at a hot site. *)
  let standalone = Array.make count Cold and called_hot = Array.make count false in
  List.iter
    (fun u ->
      if u <> Call_graph.start_unit && (graph.recursive_by_unit.(u) || called_hot.(u)) then standalone.(u) <- Hot;
      List.iter (fun c -> called_hot.(c) <- true) hot_calls.(context_index standalone.(u)).(u))
    (List.rev (Array.to_list graph.callee_first));
  { facts; memory; graph; verdicts; copies; sites; cold; hot; sizes; standalone }

let reason_text = function Barred v -> verdict_text v | Over_budget -> "budget" | Over_cap -> "plan cap" | Too_big -> "size"

(* Each function's verdict and sizes, `name: verdict (cold N, hot M nodes)`,
   in written order: the tests' and a dump's view. *)
let verdict_lines t =
  List.init (Array.length t.verdicts - 1) (fun i ->
      let u = i + 1 in
      Printf.sprintf "%s: %s (cold %d, hot %d nodes)" (Call_graph.name t.graph u) (verdict_text t.verdicts.(u)) t.sizes.(0).(u) t.sizes.(1).(u))

(* Each body's plans, the tests' and a dump's view: `f/Cold: ...` and
   `f/Hot: ...`, each site `g@line:col copy Hot` or `g@line:col call
   (budget)`, the plan its own body is lowered in marked `(lowered)`;
   `_start` has its Cold plan alone. *)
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

(* The call graph Inlining decided over, the program's one
   (Constant_arrays reads its directly_called). *)
let call_graph t = t.graph

(* The context [binding]'s own body is lowered in (`_start`'s, when
   [binding] is None: Cold). *)
let standalone_context t binding =
  match Option.bind binding (Call_graph.unit_of_binding t.graph) with Some u -> t.standalone.(u) | None -> Cold

(* The context the top-level function at [order] in Program_facts'
   function order lowers its own body in: its unit, 1 + its order
   (Call_graph's numbering), never found by its name (q218). *)
let standalone_of_order t order =
  let u = order + 1 in
  if u < 1 || u >= Array.length t.standalone then invalid_arg "Inlining.standalone_of_order: no top-level function at that order" else t.standalone.(u)

(* The callee [call] copies in a body lowered in [context], and the copy's
   context, else None. Unrolled_loops counts a copy's nodes where it lands. *)
let copied_at t ~context (call : expression) =
  match Nodes.find_opt (if context = Cold then t.cold else t.hot) call, call with
  | Some (Copied c), Call { callee = Name (_, Local { binding; _ }, _); _ } ->
      Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> Option.map (fun (copy : copy) -> (copy.callee, c)) t.copies.(u))
  | _ -> None

type plan = { copy : copy; context : context; arguments : argument list }

(* Whether [binding] is a local of the target's where [in_start] says the
   code is lowered (wasm's Lower.place_of_binding's rule): one not
   top-level, or, in `_start`, a top-level binding `_start` keeps as its
   own (memory.start_locals). *)
let is_target_local t ~in_start binding : bool =
  (not (B.mem t.facts.top_level binding)) || (in_start && t.memory.start_locals binding)

let is_replaced t binding : bool = t.memory.replaced_bindings binding

(* The call [call] of [binding] with [arguments], in a body lowered in
   [context], in `_start` when [in_start], where [read_literal] gives the
   literal a name is read as where the call stands (Constant_bindings: a
   top-level constant, an enclosing copy's Constant parameter, an unrolled
   item): its plan when its site's decision is a copy, else None (the call
   stays a call). An argument that is such a name is planned Constant with
   its literal, as a literal argument is: it has no local to alias, and a
   Fresh local would only store what every read can write as an
   immediate. *)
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
                  (* No compiled program reaches the Fresh here: Lower_refusals
                     refuses an assignment or a step used as a value ("an
                     assignment used as a value"), so no argument writes a
                     local. It stays as the guard for when those are lowered. *)
                  let later_writes = written_bindings (Long_lists.map (fun (e : element) -> match e with Single x | Spread (x, _) -> Expression x) later) in
                  if B.mem later_writes b then Fresh else Aliased b
              | _ -> Fresh
            in
            a :: planned (i + 1) later
      in
      Some { copy; context = copy_context; arguments = planned 0 arguments }
