let read path = In_channel.with_open_bin path In_channel.input_all

let verdict path oracle_path got =
  let oracle = read oracle_path in
  if got = oracle then None
  else
    match Oracle_compare.first_difference oracle got with
    | Some (line, expected, actual) ->
      Some (Printf.sprintf "%s, line %d:\n    oracle: %s\n    port:   %s" oracle_path line expected actual)
    | None -> Some (path ^ ", differs, but no line does (a line break)")

let () =
  match Sys.argv with
  | [| _; folder; goldens_path |] ->
    let goldens = Oracle_compare.parsed_goldens (read goldens_path) in
    let differing = ref [] in
    let note = function None -> 0 | Some detail -> differing := detail :: !differing; 1 in
    let console = Corpus.programs folder ~marker:".out" in
    let out_differ = ref 0 and counts_differ = ref 0 and every_differ = ref 0 in
    List.iter
      (fun path ->
        match Vm_runs.console (Oracle_compare.text path) with
        | Error why ->
          out_differ := !out_differ + note (Some (path ^ ", " ^ why));
          incr counts_differ;
          incr every_differ
        | Ok run ->
          out_differ := !out_differ + note (verdict path (path ^ ".out") run.out);
          counts_differ := !counts_differ + note (verdict path (path ^ ".counts") run.counts);
          every_differ := !every_differ + note (verdict path (path ^ ".every.counts") run.every_counts))
      console;
    let canvas = Corpus.programs folder ~marker:".log" in
    let logs_differ =
      List.fold_left
        (fun differ path ->
          match Vm_runs.canvas goldens ~path (Oracle_compare.text path) with
          | Ok printed -> differ + note (verdict path (path ^ ".log") printed)
          | Error why -> differ + note (Some (path ^ ", " ^ why)))
        0 canvas
    in
    let total_console = List.length console and total_canvas = List.length canvas in
    Printf.printf "vm out: %d of %d match\n" (total_console - !out_differ) total_console;
    Printf.printf "vm counts: %d of %d match\n" (total_console - !counts_differ) total_console;
    Printf.printf "vm every counts: %d of %d match\n" (total_console - !every_differ) total_console;
    Printf.printf "vm logs: %d of %d match\n" (total_canvas - logs_differ) total_canvas;
    List.iteri (fun i detail -> if i < 10 then Printf.printf "  %s\n" detail) (List.rev !differing);
    if !differing <> [] || total_console = 0 || total_canvas = 0 then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/vm/programs> <oracles/vm/goldens.txt>\n" Sys.argv.(0);
    exit 2
