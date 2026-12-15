(* The wasm backend's inliner (W9): which calls of top-level functions the
   lowering writes as a copy of the callee's body instead of a call. One
   algorithm over prepared inputs, one entry (decided); Lower's
   inlined_call is the rewrite, and its Call arm asks plan.

   The prepared inputs, each made once:
   - the call graph and its SCCs, callee first (Call_graph);
   - each function's size: its statement and expression nodes, plus, for
     each call it makes of a function inlined, that function's size (so a
     copy's copies are counted where they land);
   - what a body holds: in a module that frees, an Escapes site the
     function owns, or a loop Pass_reset proves, refuses it (a copy has no
     slots, no O2 frees, no scalar fields and no marks; Lower asserts that
     each of those facts answers nothing inside a copy);
   - which parameters the body assigns or steps.

   The one decision, callee first: a function is inlined when it is in no
   cycle of calls, its body holds neither, and its size is at most
   [bound]. Its verdict keeps its reason (verdict_text). Each call of it is
   then planned here: each argument Fresh (its value into a new local) or
   Aliased (the parameter reads the caller's local itself: the argument is
   a local's name, the body never writes that parameter, and no later
   argument writes that local, which the copy would otherwise see), or
   Constant (a number, boolean or string literal for a parameter the body
   never writes: each read of the parameter is the literal, one const,
   with no local); and
   the copy's exit, Falls_through when its one `return` is its last
   statement (or a void body has none), else Block.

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
  graph : Call_graph.t;
  verdicts : verdict array;  (* by unit; `_start`'s is Recursive's never-asked stand-in *)
  sizes : int array;  (* by unit, after its own copies *)
  copies : copy option array;  (* by unit: Some for each function inlined *)
}

(* A body's own size: its statements and expressions. *)
let own_size statements =
  let n = ref 0 in
  Tree_nodes.iter (function Tree_nodes.An_expression _ | Tree_nodes.A_statement _ -> incr n | Tree_nodes.A_pattern _ -> ()) statements;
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

let exit_shape (d : declared_function) =
  let returns = ref 0 in
  Tree_nodes.iter (function Tree_nodes.A_statement (Return _) -> incr returns | _ -> ()) d.statements;
  let last_returns : bool = match List.rev d.statements with Return _ :: _ -> true | _ -> false in
  if !returns = 0 || (!returns = 1 && last_returns) then Falls_through else Block

let decided (facts : Program_facts.t) (program : program) ~(frees : (Escapes.t * Pass_reset.t) option) : t =
  let graph = Call_graph.of_program facts program in
  let count = Array.length graph.names in
  let functions = Array.of_list facts.function_order in
  let owners = Hashtbl.create 16 in
  Option.iter (fun (escapes, _) -> List.iter (fun (s : Escapes.site) -> Hashtbl.replace owners s.owner ()) (Escapes.sites escapes)) frees;
  let verdicts = Array.make count Recursive and sizes = Array.make count 0 and copies = Array.make count None in
  Array.iter
    (fun u ->
      if u <> Call_graph.start_unit then begin
        let f = functions.(u - 1) in
        let d = f.definition in
        let size =
          List.fold_left (fun size c -> match copies.(c) with Some _ -> size + sizes.(c) | None -> size) (own_size d.statements) graph.calls.(u)
        in
        sizes.(u) <- size;
        let verdict =
          if graph.recursive_by_unit.(u) then Recursive
          else if Hashtbl.mem owners d.name then Owns_a_site
          else if (match frees with Some (_, passes) -> holds_a_proved_loop passes d.statements | None -> false) then Holds_a_proved_loop
          else if size > bound then Too_big
          else Inlined
        in
        verdicts.(u) <- verdict;
        if verdict = Inlined then begin
          let written_set = written_bindings d.statements in
          let written = Array.of_list (Long_lists.mapi (fun i _ -> B.mem written_set (Binding.nth d.base i)) d.parameters.names) in
          copies.(u) <- Some { callee = f; exit = exit_shape d; written }
        end
      end)
    graph.callee_first;
  { graph; verdicts; sizes; copies }

(* Each function's verdict, `name: verdict (N nodes)`, in written order:
   the tests' and a dump's view. *)
let verdict_lines t =
  List.init (Array.length t.verdicts - 1) (fun i ->
      let u = i + 1 in
      Printf.sprintf "%s: %s (%d nodes)" (Call_graph.name t.graph u) (verdict_text t.verdicts.(u)) t.sizes.(u))

type plan = { copy : copy; arguments : argument list }

(* A call of [binding] with [arguments]: its plan when the function is
   inlined, else None (the call stays a call). *)
let plan t binding (arguments : element list) =
  match Option.bind (Call_graph.unit_of_binding t.graph binding) (fun u -> t.copies.(u)) with
  | None -> None
  | Some copy ->
      let rec planned i = function
        | [] -> []
        | (argument : element) :: later ->
            let a =
              match argument with
              | Single ((Number _ | Boolean _ | Text _) as literal) when i < Array.length copy.written && not copy.written.(i) -> Constant literal
              | Single (Name (_, Local { binding = b; _ }, _)) when i < Array.length copy.written && not copy.written.(i) ->
                  let later_writes = written_bindings (Long_lists.map (fun (e : element) -> match e with Single x | Spread (x, _) -> Expression x) later) in
                  if B.mem later_writes b then Fresh else Aliased b
              | _ -> Fresh
            in
            a :: planned (i + 1) later
      in
      Some { copy; arguments = planned 0 arguments }
