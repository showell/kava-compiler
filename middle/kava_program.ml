(* The steps a program is read by, in KavaProgram.found_of's order. *)

type owned = { reader : Reader_facts.t; tree : Resolve.resolved_program; found : Ownership_facts.found }

let owned ~file text =
  let ( let* ) = Result.bind in
  let* reader = Kava_reader.read ~file text in
  let* () = Rules_on_reader.claims_measured reader in
  let* () = Rules_on_reader.ghosts_kept_apart reader in
  let* tree = Ownership.parse_blanked reader Expects_as_code in
  let* () = Expects_read_only.expects_read_only reader tree.tree in
  let* found = Ownership.found reader tree in
  Ok { reader; tree; found }
