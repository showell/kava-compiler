type owned = {
  reader : Reader_facts.t;
  types : Tree_types.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  uses : Global_uses.t;
  found : Ownership_facts.found;
}

let owned ~file text =
  let ( let* ) = Result.bind in
  let* reader = Kava_reader.read ~file text in
  let* () = Rules_on_reader.ghosts_kept_apart reader in
  let* parsed = Ownership.parsed_blanked reader in
  let* () = Expects_read_only.writes_refused reader parsed.tree in
  let* tree = One_effect.kava_tree parsed in
  let types = Tree_types.of_program reader tree in
  let* () = Rules_on_reader.claims_measured reader types tree in
  let* () = Expects_read_only.expects_read_only reader tree.tree in
  let bindings = Bindings_walk.facts tree in
  let kinds = Receiver_kinds.table bindings in
  let own_calls = Rules_on_bindings.own_calls bindings in
  let* () = Rules_on_bindings.defaults_held bindings in
  let* () = Rules_on_bindings.calls_held bindings own_calls in
  let* () = Rules_on_bindings.builtins_kept bindings kinds in
  let* () = Builtin_spellings.spellings_held reader in
  let uses = Global_uses.of_program (Ast.as_block tree.tree) in
  let* found = Ownership.found types tree ~uses in
  Ok { reader; types; tree; bindings; kinds; uses; found }

type ruled = { owned : owned }

let ruled ~file text =
  let ( let* ) = Result.bind in
  let* owned = owned ~file text in
  let { reader; bindings; _ } = owned in
  let* () = Rules_on_both.handovers_held reader bindings in
  let* () = Rules_on_bindings.block_functions_held bindings in
  let* () = Early_calls.early_calls_held owned.tree in
  let* () = Early_calls.case_declarations_held owned.tree in
  let* () = Rules_on_reader.enforced_only reader Enforced_only in
  Ok { owned }

type typed = { ruled : ruled; proved : Typing.proved }

let typed ~file text =
  let ( let* ) = Result.bind in
  let* ruled = ruled ~file text in
  let { reader; types; tree; bindings; found; _ } = ruled.owned in
  let* proved = Typing.proved_program ~loans:found.loans ~bare_items:found.bare_items reader ~types tree ~written_methods:bindings.written_methods in
  Ok { ruled; proved }

type read = { typed : typed; compilers_tree : Ast.program; program_traps : Trap.t list; expect_traps : Trap.t list }

exception Found

let has_node test statements : bool =
  try
    Tree_nodes.iter (fun node -> if test node then raise Found) statements;
    false
  with Found -> true

let is_function_node (node : Tree_nodes.node) : bool = match node with An_expression (Function _) | A_statement (Function_declaration _) -> true | _ -> false

let compilers_tree (resolved : Resolve.resolved_program) : Ast.program =
  let statements = Ast.statements_without_expects resolved.tree in
  { statements; scope = resolved.tree.scope; captures = resolved.tree.captures && has_node is_function_node statements }

let expect_spans (resolved : Resolve.resolved_program) : Edits.span array =
  Array.of_list
    (List.filter_map
       (fun (item : Ast.item) -> match item with Expect { span; _ } -> Some { Edits.start = span.start_offset; stop = span.end_offset } | Statement _ | Type_alias _ -> None)
       resolved.tree.items)

let is_inside_any (spans : Edits.span array) offset : bool =
  let rec search low high =
    if low >= high then false
    else
      let middle = (low + high) / 2 in
      let span = spans.(middle) in
      if offset < span.start then search low middle else if offset >= span.stop then search (middle + 1) high else true
  in
  search 0 (Array.length spans)

let read ~file text =
  let ( let* ) = Result.bind in
  let* typed = typed ~file text in
  let tree = typed.ruled.owned.tree in
  let spans = expect_spans tree in
  let expect_traps, program_traps = List.partition (fun (trap : Trap.t) -> is_inside_any spans trap.position.offset) typed.proved.traps in
  Ok { typed; compilers_tree = compilers_tree tree; program_traps; expect_traps }
