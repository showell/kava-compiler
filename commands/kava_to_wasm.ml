(* kava_to_wasm: a kava program to a wasm module (the wasm design's
   driver). Usage: kava_to_wasm <file.kava> <out.wasm> [exports=a,b]
   [keep=a,b]: the exports a page calls (Lower_exports), none for a WASI
   command, and the keep set, the exports among them the page calls in the
   frame whose memory it keeps (its buffer's; Lower_exports' contract). A
   keep export may grow the array it is handed, so the page may hand it
   one only in the keep frame.
   Writes the module and exits 0; or prints kava's refusal or the
   lowering's "not compiled yet" to stderr and exits 1; on kava's bug (the
   lowering's Failure, every text of which starts `kava bug:`, or its
   Invalid_argument, a form its refusals let through), prints it and exits
   3. *)

let usage () = prerr_endline "usage: kava_to_wasm <file.kava> <out.wasm> [exports=a,b] [keep=a,b]"; exit 2

let () =
  match Array.to_list Sys.argv with
  | _ :: source :: output :: named -> (
      let names text = List.filter (( <> ) "") (String.split_on_char ',' text) in
      let exports, keep =
        List.fold_left
          (fun (exports, keep) argument ->
            match String.split_on_char '=' argument with
            | [ "exports"; given ] when exports = None -> (Some (names given), keep)
            | [ "keep"; given ] when keep = None -> (exports, Some (names given))
            | _ -> usage ())
          (None, None) named
      in
      let exports = Option.value ~default:[] exports and keep = Option.value ~default:[] keep in
      let text = In_channel.with_open_bin source In_channel.input_all in
      match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) ~exports ~keep ~free_body:Wasm_backend.Strings_runtime.Listing text with
      | exception Failure why -> prerr_endline why; exit 3
      | exception Invalid_argument why -> prerr_endline ("kava bug: the lowering met what its refusals let through: " ^ why); exit 3
      | Compiled compiled -> Out_channel.with_open_bin output (fun channel -> output_string channel compiled.bytes)
      | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
      | Lowering_refused refusal -> prerr_endline (Wasm_lowering.Lower_refusals.text refusal); exit 1)
  | _ -> usage ()
