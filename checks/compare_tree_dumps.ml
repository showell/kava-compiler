let dumped (program : string) : string =
  match Middle.Kava_program.read ~file:(Filename.basename program) (Corpus.read_source program) with
  | Error (refusal : Middle.Refusal.t) -> "kava refused it: " ^ refusal.why ^ "\n"
  | Ok read -> (
      let built = X86_lowering.Program_executable.counted_tree ~file:(Filename.basename program) read in
      match built.tree with
      | Ok tree -> Tree_dump.program_text built.facts tree
      | Error (r : Lowering_facts.Counted_tree.refusal) -> "the tree refused it: " ^ r.what ^ "\n")

let () =
  match Sys.argv with
  | [| _; dumps; output; take |] ->
      let held = Corpus.files_under ~suffix:".tree" dumps in
      let differ = ref 0 in
      List.iter
        (fun path ->
          let program = Filename.chop_suffix path ".tree" in
          let text = dumped program in
          let written = Filename.concat output (String.map (fun c -> if c = '/' then '_' else c) (Corpus.key program) ^ ".tree") in
          Out_channel.with_open_bin written (fun c -> output_string c text);
          if take = "take" then Out_channel.with_open_bin path (fun c -> output_string c text)
          else if In_channel.with_open_bin path In_channel.input_all <> text then begin
            incr differ;
            Printf.printf "DIFFER %s: this run's dump (%s) is not the held one\n" path written
          end)
        held;
      Printf.printf "TREE DUMPS: %d of %d held dumps equal\n" (List.length held - !differ) (List.length held)
  | _ -> prerr_endline "usage: compare_tree_dumps <oracles/tree> <out folder> <take|hold>"; exit 2
