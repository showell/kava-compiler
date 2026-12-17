(* The wasm backend's inliner (W9): which calls of top-level functions the
   lowering writes as a copy of the callee's body instead of a call. One
   algorithm over prepared inputs, one entry (decided); Lower's
   inlined_call is the rewrite, and its Call arm asks plan.

   The prepared inputs, each made once:
   - the call graph and its SCCs, callee first (Call_graph);
   - each function's size: its statement and expression nodes (but the
     field reads and literals value records make free, own_size), plus, for
     each call it makes of a function inlined, that function's size (so a
     copy's copies are counted where they land);
   - what a body holds: in a module that frees, an Escapes site the
     function owns, or a loop Pass_reset proves, refuses it (a copy has no
     slots, no O2 frees, no scalar fields and no marks; Lower asserts that
     each of those facts answers nothing inside a copy);
   - which parameters the body assigns or steps;
   - each binding's kind (Program_facts), which bindings are wasm locals
     (not top-level, or `_start`'s own: a top-level binding no function
     names, in a module that frees), and which Scalar_sites replaces.

   The one decision, callee first: a function is inlined when it is in no
   cycle of calls, its body holds neither, and its size is at most
   [bound]. Its verdict keeps its reason (verdict_text). Each call of it is
   then planned here, the plan the lowering obeys: each argument Fresh
   (its value into a new local) or Aliased (the parameter reads the
   caller's local itself: the argument is the name of a wasm local of the
   parameter's kind, not a replaced object's and not a parameter the
   enclosing copy reads as a constant, the body never writes that
   parameter, and no later argument writes that local, which the copy
   would otherwise see), or
   Constant (a number, boolean or string literal for a parameter the body
   never writes: each read of the parameter is the literal, one const,
   with no local); and
   the copy's exit, Falls_through when its one `return` is its last
   top-level statement or it is void with none, else Block.

   Every function is still lowered as itself too, so indexes, exports and
   the facts keyed by function stay as they are; dropping a function no
   call reaches any more is a later step. *)

open Ast
module B = Program_facts.Binding_table

(* The most nodes a copy may have, after its own copies: 77 takes in the
   nibble race's step (49) and f with step copied in (77), its hot calls;
   the timed races decide whether it stays. *)
let bound = 77

type verdict = Inlined | Recursive | Owns_a_site | Holds_a_proved_loop | Too_big

let verdict_text = function
  | Inlined -> "inlined"
  | Recursive -> "recursive"
  | Owns_a_site -> "owns an allocation site"
  | Holds_a_proved_loop -> "holds a proved loop"
  | Too_big -> "too big"

type exit = Falls_through | Block

type argument = Fresh | Aliased of Binding.t | Constant of expression

(* A function's copy, where it is inlined: itself, its exit, and which of
   its parameters its body writes. *)
type copy = { callee : Program_facts.top_function; exit : exit; written : bool array }

type t = {
  facts : Program_facts.t;
  frees : (Escapes.t * Pass_reset.t * Scalar_sites.t) option;
  graph : Call_graph.t;
  verdicts : verdict array;  (* by unit; `_start`'s is Recursive's never-asked stand-in *)
  sizes : int array;  (* by unit, after its own copies *)
  copies : copy option array;  (* by unit: Some for each function inlined *)
}

(* A body's own size: its statements and expressions, each one, but for
   what value records (Value_records) make free: a field read of a flat
   form is the receiver's one local read (the receiver is counted, the read
   is not), and a flat record literal is its fields' values (they are
   counted, the literal is not). So a record's code is measured as the
   same code over scalars is. *)
let own_size values statements =
  let n = ref 0 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Member { receiver; _ }) when Value_records.is_flat_form values receiver -> ()
      | Tree_nodes.An_expression (Object_lit _ as e) when Value_records.is_flat_literal values e -> ()
      | Tree_nodes.An_expression _ | Tree_nodes.A_statement _ -> incr n
      | Tree_nodes.A_pattern _ -> ())
    statements;
  !n

let holds_a_proved_loop passes statements : bool =
  let found = ref false in
  Tree_nodes.iter (function Tree_nodes.A_statement s when Pass_reset.is_proved passes s -> found := true | _ -> ()) statements;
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
  let is_void : bool = match f.signature with Some { result = Some _; _ } -> false | _ -> true in
  if (!returns = 0 && is_void) || (!returns = 1 && last_returns) then Falls_through else Block

let decided ?(owner_functions = []) (facts : Program_facts.t) (program : program) ~(values : Value_records.t) ~(frees : (Escapes.t * Pass_reset.t * Scalar_sites.t) option) : t =
  let graph = Call_graph.of_program facts program in
  let count = Array.length graph.names in
  let functions = Array.of_list facts.function_order in
  let owners = Hashtbl.create 16 in
  Option.iter (fun (escapes, _, _) -> List.iter (fun (s : Escapes.site) -> Hashtbl.replace owners s.owner ()) (Escapes.sites escapes)) frees;
  (* A function with an owner (Owned_frees) is refused as one owning a site:
     its owners' releases at its scopes' ends have no place in a copy. *)
  List.iter (fun name -> Hashtbl.replace owners name ()) owner_functions;
  let verdicts = Array.make count Recursive and sizes = Array.make count 0 and copies = Array.make count None in
  Array.iter
    (fun u ->
      if u <> Call_graph.start_unit then begin
        let f = functions.(u - 1) in
        let d = f.definition in
        let size =
          List.fold_left (fun size c -> match copies.(c) with Some _ -> size + sizes.(c) | None -> size) (own_size values d.statements) graph.calls.(u)
        in
        sizes.(u) <- size;
        let verdict =
          if graph.recursive_by_unit.(u) then Recursive
          else if Hashtbl.mem owners d.name then Owns_a_site
          else if (match frees with Some (_, passes, _) -> holds_a_proved_loop passes d.statements | None -> false) then Holds_a_proved_loop
          else if size > bound then Too_big
          else Inlined
        in
        verdicts.(u) <- verdict;
        if verdict = Inlined then begin
          let written_set = written_bindings d.statements in
          let written = Array.of_list (Long_lists.mapi (fun i _ -> B.mem written_set (Binding.nth d.base i)) d.parameters.names) in
          copies.(u) <- Some { callee = f; exit = exit_shape f; written }
        end
      end)
    graph.callee_first;
  { facts; frees; graph; verdicts; sizes; copies }

(* Each function's verdict, `name: verdict (N nodes)`, in written order:
   the tests' and a dump's view. *)
let verdict_lines t =
  List.init (Array.length t.verdicts - 1) (fun i ->
      let u = i + 1 in
      Printf.sprintf "%s: %s (%d nodes)" (Call_graph.name t.graph u) (verdict_text t.verdicts.(u)) t.sizes.(u))

(* The call graph Inlining decided over, the program's one
   (Constant_arrays reads its directly_called). *)
let call_graph t = t.graph

(* [binding]'s function when it is inlined (its calls become copies),
   else None. Unrolled_loops counts a copy's nodes where it lands. *)
let copied_function t binding =
  Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> Option.map (fun (c : copy) -> c.callee) t.copies.(u))

type plan = { copy : copy; arguments : argument list }

(* Whether [binding] is a wasm local where [in_start] says the code is
   lowered (Lower.place_of_binding's rule): one not top-level, or, in
   `_start` of a module that frees, a top-level binding no function names. *)
let is_wasm_local t ~in_start binding : bool =
  (not (B.mem t.facts.top_level binding))
  || (in_start && match t.frees with Some (escapes, _, _) -> not (Escapes.is_named_by_a_function escapes binding) | None -> false)

let is_replaced t binding : bool =
  match t.frees with Some (_, _, scalars) -> Scalar_sites.site_of_binding scalars binding <> None | None -> false

(* A call of [binding] with [arguments], in `_start` when [in_start], where
   [is_constant] says which names the enclosing copies read as constants:
   its plan when the function is inlined, else None (the call stays a
   call). *)
let plan t ~in_start ~(is_constant : Binding.t -> bool) binding (arguments : element list) =
  match Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> t.copies.(u)) with
  | None -> None
  | Some copy ->
      let kinds = Array.of_list (Program_facts.parameter_kinds copy.callee) in
      let is_aliasable i b : bool =
        i < Array.length kinds
        && kinds.(i) <> None
        && (match Program_facts.binding_kind t.facts b, kinds.(i) with Some k, Some kind -> Value_kind.equal k kind | _ -> false)
        && is_wasm_local t ~in_start b
        && (not (is_replaced t b))
        && not (is_constant b)
      in
      let rec planned i = function
        | [] -> []
        | (argument : element) :: later ->
            let a =
              match argument with
              | Single ((Number _ | Boolean _ | Text _) as literal) when i < Array.length copy.written && not copy.written.(i) -> Constant literal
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
      Some { copy; arguments = planned 0 arguments }
