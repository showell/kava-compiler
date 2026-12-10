(* Hand-written, not generated. kava's `tree` mode in OCaml: prints the
   resolved tree of a file's text (Ast_lines.resolved_lines_of), as one process
   per input, for the timing (scripts/time_parse.shale).

     tree.exe <file> *)

let () =
  match Sys.argv with
  | [| _; path |] -> print_string (Ast_lines.resolved_lines_of (In_channel.with_open_bin path In_channel.input_all))
  | _ ->
    prerr_endline "usage: tree.exe <file>";
    exit 2
