(* kava_to_wasm: a kava program to a wasm module (the wasm design's
   driver; W3's slice). Usage: kava_to_wasm <file.kava> <out.wasm>. Writes
   the module and exits 0; or prints kava's refusal or the lowering's "not
   compiled yet" to stderr and exits 1. *)

let () =
  match Sys.argv with
  | [| _; source; output |] -> (
      let text = In_channel.with_open_bin source In_channel.input_all in
      match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) text with
      | Compiled bytes -> Out_channel.with_open_bin output (fun channel -> output_string channel bytes)
      | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
      | Not_compiled_yet refusal -> prerr_endline (Wasm_lowering.Lower_refusals.text refusal); exit 1)
  | _ -> prerr_endline "usage: kava_to_wasm <file.kava> <out.wasm>"; exit 2
