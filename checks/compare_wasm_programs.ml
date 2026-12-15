(* The wasm programs' compare, its compiling half (scripts/wasm_programs_compare.shale):
   every `.wasm-run` oracle under oracles/wasm/programs/ and
   oracles/wasm/extra/, its program (the `.kava` beside it) compiled by
   Program_module. A module is written to the output folder and named in
   its manifest.txt with the oracle's path, for checks/wasm_programs.mjs to
   run and hold; a refusal is counted by its reason. Kava refusing a
   program that has a run oracle, or the lowering stopping on kava's bug
   (Node_kinds' coverage gate), is a difference, listed. The manifest's
   first line is `total <T> refused <R> kava-refused <K>`. Prints the
   refusals' counts by reason. Usage: compare_wasm_programs <oracles/wasm> <out folder>. *)

let rec oracles_under folder =
  let entries = Sys.readdir folder in
  Array.sort compare entries;
  Array.fold_left
    (fun found entry ->
      let path = Filename.concat folder entry in
      if Sys.is_directory path then Long_lists.append found (oracles_under path)
      else if Filename.check_suffix entry ".wasm-run" then Long_lists.append found [ path ]
      else found)
    [] entries

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let runs =
        Long_lists.append (oracles_under (Filename.concat oracles "programs"))
          (let extra = Filename.concat oracles "extra" in if Sys.file_exists extra then oracles_under extra else [])
      in
      let reasons = Hashtbl.create 16 in
      let manifest = Buffer.create 4096 in
      let refused = ref 0 and kava_refused = ref 0 in
      List.iteri
        (fun i run ->
          let source = Filename.chop_suffix run ".wasm-run" in
          let text = In_channel.with_open_bin source In_channel.input_all in
          match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) text with
          | exception Failure why ->
              incr kava_refused;
              Printf.printf "DIFFER %s: %s\n" source why
          | Compiled bytes ->
              let name = Printf.sprintf "m%03d.wasm" i in
              Out_channel.with_open_bin (Filename.concat output name) (fun c -> output_string c bytes);
              Buffer.add_string manifest (Printf.sprintf "%s\t%s\n" name run)
          | Kava_refused why ->
              incr kava_refused;
              Printf.printf "DIFFER %s: kava refused it: %s\n" source why
          | Lowering_refused refusal ->
              incr refused;
              let what = refusal.what in
              Hashtbl.replace reasons what (1 + Option.value ~default:0 (Hashtbl.find_opt reasons what)))
        runs;
      let sorted = List.sort (fun (_, a) (_, b) -> compare b a) (Hashtbl.fold (fun k v l -> (k, v) :: l) reasons []) in
      List.iter (fun (what, n) -> Printf.printf "refused %d: not compiled yet: %s\n" n what) sorted;
      Out_channel.with_open_bin (Filename.concat output "manifest.txt") (fun c ->
          Printf.fprintf c "total %d refused %d kava-refused %d\n%s" (List.length runs) !refused !kava_refused
            (Buffer.contents manifest))
  | _ -> prerr_endline "usage: compare_wasm_programs <oracles/wasm> <out folder>"; exit 2
