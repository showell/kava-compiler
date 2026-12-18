(* Hand-written, not generated. Gate 3's cut fuzz: each input under the
   folders given (each file whose name ends in `.js`) is cut short at the
   start of every [every]th token, or of its middle token when it has fewer
   (so every input the lexer reads is cut at least once; End is never cut
   at, which would be the whole text), and each cut text must give a tree or a
   fault (Front_end.resolved_program with the core library, then the printer), never
   an exception. A cut leaves a construct open in most places the parser
   can be, so it reaches the fault paths and the invariant checks
   (invalid_arg) that whole programs never do.

     fuzz_cuts.exe <every> <folder>...

   It prints one line, `cut fuzz: <cuts> cuts of <cut> inputs (one per
   <every> tokens, at least one each; <skipped> lexer faults or empty texts
   not cut): <trees> trees, <faults> faults, no exception`, or the first
   cut that raised, with its file, byte and the exception, and exits 1. *)

let () =
  match Array.to_list Sys.argv with
  | _ :: every :: (_ :: _ as folders) ->
    let every = int_of_string every in
    let all = List.concat_map (Oracle_compare.inputs ~suffix:".tree") folders in
    let line_starts text =
      let starts = ref [ 0 ] in
      String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
      Array.of_list (List.rev !starts)
    in
    let cuts = ref 0 and trees = ref 0 and faults = ref 0 and cut_inputs = ref 0 and skipped = ref 0 in
    List.iter
      (fun path ->
        let text = Oracle_compare.text path in
        match Lexer.tokens text with
        | Error _ -> incr skipped
        | Ok lexed ->
          let tokens = Array.of_list lexed in
          (* The tokens before End, the ones a cut can start at. *)
          let cuttable = Array.length tokens - 1 in
          let every_nth = List.filter (fun index -> index mod every = every - 1) (List.init (max cuttable 0) Fun.id) in
          let indices = if every_nth = [] && cuttable > 0 then [ (cuttable - 1) / 2 ] else every_nth in
          if indices = [] then incr skipped else incr cut_inputs;
          let starts = line_starts text in
          List.iter
            (fun index ->
              let token : Lexer.token = tokens.(index) in
              let cut_at = starts.(token.position.line - 1) + token.position.column - 1 in
              let cut = String.sub text 0 cut_at in
              incr cuts;
              match Front_end.resolved_program cut Ast.Core with
              | Ok _ as parsed -> ignore (Ast_lines.program_lines parsed); incr trees
              | Error _ as parsed -> ignore (Ast_lines.program_lines parsed); incr faults
              | exception escaped ->
                Printf.printf "cut fuzz: %s cut at byte %d (before token %d) raised %s\n" path cut_at index (Printexc.to_string escaped);
                exit 1)
            indices)
      all;
    if !cuts = 0 then (print_endline "cut fuzz: no cuts"; exit 1);
    Printf.printf "cut fuzz: %d cuts of %d inputs (one per %d tokens, at least one each; %d lexer faults or empty texts not cut): %d trees, %d faults, no exception\n"
      !cuts !cut_inputs every !skipped !trees !faults
  | _ ->
    prerr_endline "usage: fuzz_cuts.exe <every> <folder>...";
    exit 2
