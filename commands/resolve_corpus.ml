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
