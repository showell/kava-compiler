(* The steps a program is read by, in KavaProgram.read_steps' order, up to
   the type rules. *)

type owned = {
  reader : Reader_facts.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  searches : Lexer.source_position list;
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
  let* found = Ownership.found reader tree in
  Ok { reader; tree; bindings; kinds; searches; found }

type ruled = { owned : owned; is_judged : bool }

let ruled ~file text =
  let ( let* ) = Result.bind in
  let* owned = owned ~file text in
  let { reader; bindings; _ } = owned in
  let* () = Rules_on_both.handovers_held reader bindings in
  let* () = Rules_on_bindings.block_functions_held bindings in
  let* () = Early_calls.early_calls_held owned.tree in
  (* The static cost check (U6) would be here, in a build whose claims are
     checked; the `kava-proved 1` oracle leaves them to be measured. *)
  let* () = Rules_on_reader.enforced_only reader Enforced_only in
  Ok { owned; is_judged = Judged.is_judged reader }

let arity_reported (ruled : ruled) = if ruled.is_judged then Ok () else Rules_on_bindings.arity_held ruled.owned.bindings ruled.owned.kinds

type typed = { ruled : ruled; proved : Typing.proved }

let typed ~file text =
  let ( let* ) = Result.bind in
  let* ruled = ruled ~file text in
  let { reader; tree; bindings; _ } = ruled.owned in
  let* proved = Typing.proved_program reader tree ~written_methods:bindings.written_methods in
  (* The contracts (U7) would be here. *)
  let* () = arity_reported ruled in
  Ok { ruled; proved }
