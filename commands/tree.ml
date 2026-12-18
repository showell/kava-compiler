let () =
  match Sys.argv with
  | [| _; path |] -> print_string (Ast_lines.resolved_lines (In_channel.with_open_bin path In_channel.input_all))
  | _ ->
    prerr_endline "usage: tree.exe <file>";
    exit 2
