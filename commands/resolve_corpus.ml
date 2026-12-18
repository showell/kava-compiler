(* Hand-written, not generated. The front end's speed on its corpus
   (scripts/speeds.shale): every input of a folder of outputs (each `.tree`
   oracle's stem, as gate 3's compare finds them, its text the program's one
   source) parsed and resolved on the core library, in
   one process, with no compare and nothing printed per input. It prints
   how many it resolved and how many the front end refused (a lexer or
   parser fault), so a run that did less work shows.

     resolve_corpus.exe <folder> *)

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = Oracle_compare.inputs ~suffix:".tree" folder in
    let refused =
      List.fold_left
        (fun refused path ->
          match Front_end.resolved_program (Oracle_compare.text path) Ast.Core with
          | Ok _ -> refused
          | Error _ -> refused + 1)
        0 all
    in
    Printf.printf "front end: %d inputs parsed and resolved, %d of them refused\n" (List.length all) refused
  | _ ->
    prerr_endline "usage: resolve_corpus.exe <folder>";
    exit 2
