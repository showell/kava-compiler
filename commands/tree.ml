(* Hand-written, not generated. kava's `tree` mode in OCaml: prints the
   resolved tree of a file's text (Ast_lines.resolved_lines), as one process
   per input, for the timing (scripts/time_parse.shale).

     tree.exe <file> *)

let () =
  match Sys.argv with
  | [| _; path |] -> print_string (Ast_lines.resolved_lines (In_channel.with_open_bin path In_channel.input_all))
  | _ ->
    prerr_endline "usage: tree.exe <file>";
    exit 2
