(* The steps a program is read by, in KavaProgram.found_of's order. *)

type owned = { reader : Reader_facts.t; tree : Resolve.resolved_program; bindings : Bindings_facts.t; found : Ownership_facts.found }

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
  let* () = Rules_on_bindings.defaults_held bindings in
  let* () = Rules_on_bindings.math_held bindings in
  let* () = Rules_on_bindings.searches_held bindings in
  let* () = Rules_on_bindings.builtins_kept bindings (Receiver_kinds.table bindings) in
  let* found = Ownership.found reader tree in
  Ok { reader; tree; bindings; found }
