(* Hand-written, not generated. kava's `tokens` mode in OCaml: prints
   TokenLines' lines for a file's text. kava takes the text as its
   arguments after the file name, joined with nothing between, so the text
   is the file's bytes as they are.

     tokens.exe <file> *)

let () =
  match Sys.argv with
  | [| _; path |] ->
    let text = In_channel.with_open_bin path In_channel.input_all in
    print_string (Token_lines.lines_of text)
  | _ ->
    prerr_endline "usage: tokens.exe <file>";
    exit 2
