(* The wasm programs' compare, its compiling half (scripts/wasm_programs_compare.shale):
   every `.wasm-run` oracle under oracles/wasm/programs/ and
   oracles/wasm/extra/, its program (the `.kava` beside it) compiled by
   Program_module. The oracles' counts are held first: oracles/wasm/MANIFEST's
   `runs` against the `.wasm-run` files under programs/, and
   oracles/wasm/extra/MANIFEST, one program a line, against extra/'s, so a
   missing oracle fails the compare. A module is written to the output
   folder and named in its manifest.txt with the oracle's path, for
   checks/wasm_programs.mjs to run and hold; a refusal is counted by its
   reason. Kava refusing a program that has a run oracle, and the lowering
   stopping on kava's bug (a Failure: Node_kinds' coverage gate, a kind
   disagreeing), are differences, listed. The manifest's first line is
   `total <T> refused <R> kava-refused <K> kava-bugs <B>`. Prints the
   refusals' counts by reason. Usage: compare_wasm_programs <oracles/wasm> <out folder>. *)

(* The `.wasm-run` files under [folder], sorted, in one walk. *)
let oracles_under folder =
  let rec walk folder found =
    let entries = Sys.readdir folder in
    Array.sort compare entries;
    Array.fold_left
      (fun found entry ->
        let path = Filename.concat folder entry in
        if Sys.is_directory path then walk path found
        else if Filename.check_suffix entry ".wasm-run" then path :: found
        else found)
      found entries
  in
  List.rev (walk folder [])

let file_lines path = String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all)

let stop why = prerr_endline ("compare_wasm_programs: " ^ why); exit 1

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let programs = oracles_under (Filename.concat oracles "programs") in
      let runs_held =
        List.find_map
          (fun line -> match String.split_on_char '\t' line with [ "runs"; n ] -> int_of_string_opt n | _ -> None)
          (file_lines (Filename.concat oracles "MANIFEST"))
      in
      (match runs_held with
       | Some n when n = List.length programs -> ()
       | Some n -> stop (Printf.sprintf "oracles/wasm/MANIFEST holds %d runs, and programs/ has %d .wasm-run files" n (List.length programs))
       | None -> stop "oracles/wasm/MANIFEST names no `runs` count");
      let extra_folder = Filename.concat oracles "extra" in
      let extra = oracles_under extra_folder in
      let listed =
        List.filter_map
          (fun line -> if line = "" then None else Some (Filename.concat extra_folder (line ^ ".wasm-run")))
          (file_lines (Filename.concat extra_folder "MANIFEST"))
      in
      if List.sort compare listed <> extra then
        stop "oracles/wasm/extra/MANIFEST and the extra folder's .wasm-run files differ";
      let runs = Long_lists.append programs extra in
      let reasons = Hashtbl.create 16 in
      let manifest = Buffer.create 4096 in
      let refused = ref 0 and kava_refused = ref 0 and kava_bugs = ref 0 in
      List.iteri
        (fun i run ->
          let source = Filename.chop_suffix run ".wasm-run" in
          let text = In_channel.with_open_bin source In_channel.input_all in
          match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) text with
          | exception Failure why ->
              incr kava_bugs;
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
          Printf.fprintf c "total %d refused %d kava-refused %d kava-bugs %d\n%s" (List.length runs) !refused !kava_refused
            !kava_bugs (Buffer.contents manifest))
  | _ -> prerr_endline "usage: compare_wasm_programs <oracles/wasm> <out folder>"; exit 2
