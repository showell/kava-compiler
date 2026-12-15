(* kava_strip: a kava program's strip text (kava's `strip` mode, the
   middle's Kava_output.strip), the JavaScript node runs to give an
   oracles/wasm/extra plant its printed lines. Usage: kava_strip
   <file.kava>. Prints the text and exits 0; or prints kava's refusal to
   stderr and exits 1. *)

let () =
  match Sys.argv with
  | [| _; source |] -> (
      let text = In_channel.with_open_bin source In_channel.input_all in
      match Middle.Kava_program.typed ~file:(Filename.basename source) text with
      | Ok typed -> print_string (Middle.Kava_output.strip typed)
      | Error (refusal : Middle.Refusal.t) ->
          Printf.eprintf "refused: %s (line %d, column %d)\n" refusal.why refusal.position.line refusal.position.column;
          exit 1)
  | _ -> prerr_endline "usage: kava_strip <file.kava>"; exit 2
