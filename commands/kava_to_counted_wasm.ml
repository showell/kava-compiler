open Wasm_backend

let () =
  match Sys.argv with
  | [| _; source; output |] -> (
      let text = In_channel.with_open_bin source In_channel.input_all in
      match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) ~exports:[] ~keep:[] ~free_body:Strings_runtime.Listing text with
      | exception Failure why -> prerr_endline why; exit 3
      | exception Invalid_argument why -> prerr_endline ("kava bug: the lowering met what its refusals let through: " ^ why); exit 3
      | Compiled compiled ->
          Out_channel.with_open_bin output (fun channel -> output_string channel (Encode.module_bytes (Counter.counted_module compiled.wasm)))
      | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
      | Lowering_refused refusal -> prerr_endline (Wasm_lowering.Lower_refusals.text refusal); exit 1)
  | _ -> prerr_endline "usage: kava_to_counted_wasm <file.kava> <out.wasm>"; exit 2
