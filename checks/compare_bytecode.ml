(* Hand-written, not generated. The VM's V2 compare (docs/VM.md, lane 2):
   every console input under oracles/vm/programs (each file with a `.dump`
   beside it: the corpus, the refused programs, the playground's console
   and kava programs, the extras) compiled by the port and printed by the
   transpiled bytecode printer (oracles/roc/BytecodeLines.roc's
   `dump_of`, on the core library, as js-dump reads it), then a line
   `[exit <code>]` as the refresh writes after each output, against its
   `.dump` oracle byte for byte; and every canvas input (a `.canvas-dump`
   beside it) on the canvas library against that oracle, which the Roc
   printer (oracles/roc/BytecodeDump.roc) wrote, js-dump reading the core
   library only. A run that raises differs too.

     compare_bytecode.exe <oracles/vm/programs> [<loop.js> <loop.txt>]

   With the last two, also roc-js-interpreter's own dump golden,
   js/dump/loop.txt (js/dump.shale holds js-dump to it: the program's
   output alone, no `[exit]` line), against loop.js's bytecode.

   It prints `bytecode: N of M match`, then each differing input with its
   first differing line (ten at most), and exits 1 when any differs or
   none was compared. *)

let read path = In_channel.with_open_bin path In_channel.input_all

(* Every file under [folder] with a `<suffix>` oracle beside it, sorted. *)
let rec inputs ~suffix folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then inputs ~suffix path
         else if Filename.check_suffix name suffix then []
         else if Sys.file_exists (path ^ suffix) then [ path ]
         else [])

(* What the printer prints for [text] on [library], with the refresh's
   `[exit <code>]`. *)
let port_dump library text =
  match Bytecode_lines.dump_of text library with
  | Ok printed -> printed ^ "[exit 0]\n"
  | Error refusal -> refusal ^ "[exit 1]\n"

let () =
  match Sys.argv with
  | [| _; folder |] | [| _; folder; _; _ |] ->
    (* Each input with its oracle's path and what that oracle holds of a run. *)
    let corpus = List.map (fun path -> (path, path ^ ".dump", port_dump Roc_shaped_ast.Core)) (inputs ~suffix:".dump" folder) in
    (* The canvas inputs' `.canvas-dump`s, the Roc printer's on the canvas library. *)
    let canvas =
      List.map (fun path -> (path, path ^ ".canvas-dump", port_dump Roc_shaped_ast.Canvas)) (inputs ~suffix:".canvas-dump" folder)
    in
    let golden =
      match Sys.argv with
      | [| _; _; loop_js; loop_txt |] ->
        [ (loop_js, loop_txt, fun text -> match Bytecode_lines.dump_of text Roc_shaped_ast.Core with Ok printed -> printed | Error refusal -> refusal) ]
      | _ -> []
    in
    let all = corpus @ canvas @ golden in
    let differing =
      List.filter_map
        (fun (path, oracle_path, printed) ->
          let oracle = read oracle_path in
          match printed (read path) with
          | got when got = oracle -> None
          | got -> (
            match Oracle_compare.first_difference oracle got with
            | Some (line, expected, actual) -> Some (Printf.sprintf "%s, line %d:\n    oracle: %s\n    port:   %s" path line expected actual)
            | None -> Some (path ^ ", differs, but no line does (a line break)"))
          | exception e -> Some (Printf.sprintf "%s, the run broke: %s" path (Printexc.to_string e)))
        all
    in
    Printf.printf "bytecode: %d of %d match\n" (List.length all - List.length differing) (List.length all);
    List.iteri (fun i detail -> if i < 10 then Printf.printf "  %s\n" detail) differing;
    if differing <> [] || all = [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/vm/programs>\n" Sys.argv.(0);
    exit 2
