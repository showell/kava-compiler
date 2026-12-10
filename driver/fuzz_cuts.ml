(* Hand-written, not generated. Gate 3's cut fuzz: each input under the
   folders given (each file whose name ends in `.js`) is cut short at the
   start of every [every]th token, and each cut text must give a tree or a
   fault (Parser.program_of with the core library, then the printer), never
   an exception. A cut leaves a construct open in most places the parser
   can be, so it reaches the fault paths and the invariant checks
   (Crash.crash, invalid_arg) that whole programs never do.

     fuzz_cuts.exe <every> <folder>...

   It prints one line, `cut fuzz: <cuts> cuts of <inputs> inputs, one per
   <every> tokens: <trees> trees, <faults> faults, no exception`, or the
   first cut that raised, with its file, byte and the exception, and
   exits 1. *)

let () =
  match Array.to_list Sys.argv with
  | _ :: every :: (_ :: _ as folders) ->
    let every = int_of_string every in
    let all = List.concat_map Oracle_compare.inputs folders in
    let line_starts text =
      let starts = ref [ 0 ] in
      String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
      Array.of_list (List.rev !starts)
    in
    let cuts = ref 0 and trees = ref 0 and faults = ref 0 in
    List.iter
      (fun path ->
        let text = Oracle_compare.read path in
        match Lexer.tokens_of text with
        | Error _ -> ()
        | Ok tokens ->
          let starts = line_starts text in
          Array.iteri
            (fun index (token : Lexer.token) ->
              if index mod every = every - 1 then begin
                let byte = starts.(token.position.line - 1) + token.position.column - 1 in
                let cut = String.sub text 0 byte in
                incr cuts;
                match Parser.program_of cut Ast.Core with
                | Ok _ as parsed -> ignore (Ast_lines.lines_of parsed); incr trees
                | Error _ as parsed -> ignore (Ast_lines.lines_of parsed); incr faults
                | exception escaped ->
                  Printf.printf "cut fuzz: %s cut at byte %d (before token %d) raised %s\n" path byte index (Printexc.to_string escaped);
                  exit 1
              end)
            (Roc.Rlist.to_array tokens))
      all;
    if !cuts = 0 then (print_endline "cut fuzz: no cuts"; exit 1);
    Printf.printf "cut fuzz: %d cuts of %d inputs, one per %d tokens: %d trees, %d faults, no exception\n" !cuts (List.length all) every !trees !faults
  | _ ->
    prerr_endline "usage: fuzz_cuts.exe <every> <folder>...";
    exit 2
