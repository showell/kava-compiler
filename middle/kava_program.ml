(* The steps a program is read by, in KavaProgram.read_steps' order, through
   the compilers' tree; the cost check (U6) and the contracts (U7) are
   later layers. *)

type owned = {
  reader : Reader_facts.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  searches : Lexer.source_position list;
  uses : Global_uses.t;  (* what each top-level function names and writes of the top-level variables, made once *)
  found : Ownership_facts.found;
}

let owned ~file text =
  let ( let* ) = Result.bind in
  let* reader = Kava_reader.read ~file text in
  let* () = Rules_on_reader.claims_measured reader in
  let* () = Rules_on_reader.ghosts_kept_apart reader in
  let* tree = Ownership.parse_blanked reader Expects_as_code in
  let* () = Expects_read_only.expects_read_only reader tree.tree in
  (* The rules that resolve a name read the bindings, gathered once from
     the tree; the defaults rule reads them before the ownership rules run. *)
  let bindings = Bindings_walk.facts tree in
  let kinds = Receiver_kinds.table bindings in
  let searches = Rules_on_bindings.search_calls bindings in
  let* () = Rules_on_bindings.defaults_held bindings in
  let* () = Rules_on_bindings.math_held bindings in
  let* () = Rules_on_bindings.searches_held bindings searches in
  let* () = Rules_on_bindings.builtins_kept bindings kinds in
  let uses = Global_uses.of_program tree.tree in
  let* found = Ownership.found reader tree ~uses in
  Ok { reader; tree; bindings; kinds; searches; uses; found }

type ruled = { owned : owned; is_judged : bool }

let ruled ~file text =
  let ( let* ) = Result.bind in
  let* owned = owned ~file text in
  let { reader; bindings; _ } = owned in
  let* () = Rules_on_both.handovers_held reader bindings in
  let* () = Rules_on_bindings.block_functions_held bindings in
  let* () = Early_calls.early_calls_held owned.tree in
  let* () = Early_calls.case_declarations_held owned.tree in
  (* The static cost check (U6) would be here, in a build whose claims are
     checked; the `kava-proved 1` oracle leaves them to be measured. *)
  let* () = Rules_on_reader.enforced_only reader Enforced_only in
  Ok { owned; is_judged = Judged.is_judged reader }

let arity_reported (ruled : ruled) = if ruled.is_judged then Ok () else Rules_on_bindings.arity_held ruled.owned.bindings ruled.owned.kinds

type typed = { ruled : ruled; proved : Typing.proved }

let typed ~file text =
  let ( let* ) = Result.bind in
  let* ruled = ruled ~file text in
  let { reader; tree; bindings; found; _ } = ruled.owned in
  let* proved = Typing.proved_program ~loans:found.loans ~bare_items:found.bare_items reader tree ~written_methods:bindings.written_methods in
  (* The contracts (U7) would be here. *)
  let* () = arity_reported ruled in
  Ok { ruled; proved }

type read = { typed : typed; compilers_tree : Ast.program; program_traps : Trap.t list; expect_traps : Trap.t list }

exception Found

(* Whether a node of [statements] passes [test]. *)
let has_node test statements : bool =
  try
    Tree_nodes.iter (fun node -> if test node then raise Found) statements;
    false
  with Found -> true

let is_function_node (node : Tree_nodes.node) : bool = match node with An_expression (Function _) | A_statement (Function_declaration _) -> true | _ -> false

(* The top-level statements that start outside every one of [spans], and
   how many start inside one: one pass, as the starts and the spans are
   both in source order. An `expect` is blanked to its expression in the
   rules' text, so its statement starts inside its span. *)
let outside_spans (spans : Edits.span list) starts statements =
  let rec go spans starts statements kept dropped =
    match (starts, statements) with
    | [], [] -> (List.rev kept, dropped)
    | start :: starts_left, statement :: statements_left -> (
      match spans with
      | (span : Edits.span) :: spans_left when span.stop <= start -> go spans_left starts statements kept dropped
      | (span : Edits.span) :: _ when span.start <= start -> go spans starts_left statements_left kept (dropped + 1)
      | _ -> go spans starts_left statements_left (statement :: kept) dropped)
    | _ -> invalid_arg "Kava_program.outside_spans: a start for each statement"
  in
  go spans starts statements [] 0

(* The compilers' tree (docs/ARCHITECTURE.md, one parse): the typed tree with its
   top-level `expect` statements dropped, so every node, binding and
   function number is the typed tree's; the program block captures only if
   a function is left in it (the parser counted those inside an expect). An
   expect is an expression, so it declares no name the rest can read. *)
let compilers_tree (reader : Reader_facts.t) (resolved : Resolve.resolved_program) : Ast.program =
  let tree = resolved.tree in
  if reader.expects = [] then tree
  else
    let spans = Long_lists.map (Reader_facts.expect_span reader) reader.expects in
    let statements, dropped = outside_spans spans resolved.statement_starts tree.statements in
    if dropped <> List.length reader.expects then
      invalid_arg
        (Printf.sprintf "Kava_program.compilers_tree: %d expects, but %d top-level statements start inside one, a fault of kava's own" (List.length reader.expects) dropped);
    { tree with statements; captures = tree.captures && has_node is_function_node statements }

(* Whether [offset] is inside one of [spans], which are in source order
   and apart: a binary search. *)
let is_inside_any (spans : Edits.span array) offset : bool =
  let rec search low high =
    (* The spans below [low] end at or before [offset]; those from [high] start after it. *)
    if low >= high then false
    else
      let middle = (low + high) / 2 in
      let span = spans.(middle) in
      if offset < span.start then search low middle else if offset >= span.stop then search (middle + 1) high else true
  in
  search 0 (Array.length spans)

let read ~file text =
  let ( let* ) = Result.bind in
  (* The static cost check (U6) and the contracts (U7) are later layers:
     [typed] runs neither, and says where each goes. *)
  let* typed = typed ~file text in
  let { reader; tree; _ } = typed.ruled.owned in
  let spans = Array.of_list (Long_lists.map (Reader_facts.expect_span reader) reader.expects) in
  let expect_traps, program_traps = List.partition (fun (trap : Trap.t) -> is_inside_any spans trap.position.offset) typed.proved.traps in
  Ok { typed; compilers_tree = compilers_tree reader tree; program_traps; expect_traps }
