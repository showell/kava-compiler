(* kava_escapes: the review dump of a kava program's escape facts (the
   wasm design's 3.7; W8's L2), not held by any check. Usage:
   kava_escapes <file.kava> [exports=a,b]. Prints one line a site
   (Escapes.dump), then the owners, their handovers and the sites an owner
   may hold (Owned_frees.dump), then each site's live bindings (Liveness.dump), then
   the page contract's verdict for those exports
   (Lower_exports.page_checked); or what stopped the program, exit 1. *)

let () =
  match Sys.argv with
  | ([| _; source |] | [| _; source; _ |]) as argv -> (
      let exports =
        if Array.length argv = 2 then []
        else
          match String.split_on_char '=' argv.(2) with
          | [ "exports"; names ] -> List.filter (( <> ) "") (String.split_on_char ',' names)
          | _ -> prerr_endline "usage: kava_escapes <file.kava> [exports=a,b]"; exit 2
      in
      let text = In_channel.with_open_bin source In_channel.input_all in
      match Wasm_lowering.Program_module.analysed ~file:(Filename.basename source) ~exports ~keep:[] text with
      | Error why -> prerr_endline why; exit 1
      | Ok (read, facts, escapes) ->
          print_string (Wasm_lowering.Escapes.dump escapes);
          print_string (Wasm_lowering.Owned_frees.dump (Wasm_lowering.Owned_frees.of_program read facts escapes) escapes);
          print_string (Wasm_lowering.Liveness.dump (Wasm_lowering.Liveness.of_program read facts escapes));
          (let owned = Wasm_lowering.Owned_frees.of_program read facts escapes in
           let scalars = Wasm_lowering.Scalar_sites.of_program ~is_owner:(Wasm_lowering.Owned_frees.is_owner owned) read facts escapes in
           Printf.printf "proved loops %d\n" (Wasm_lowering.Pass_reset.proved_count (Wasm_lowering.Pass_reset.proved_loops read facts escapes scalars)));
          (let values = Wasm_lowering.Value_records.of_program read facts in
           let owned = Wasm_lowering.Owned_frees.of_program read facts escapes in
           let scalars = Wasm_lowering.Scalar_sites.of_program ~is_owner:(Wasm_lowering.Owned_frees.is_owner owned) ~counted:true read facts escapes in
           let passes = Wasm_lowering.Pass_reset.proved_loops read facts escapes scalars in
           print_string (Wasm_lowering.String_counts.dump facts (Wasm_lowering.String_counts.of_program read facts ~escapes ~passes ~scalars ~owned ~values)));
          match Wasm_lowering.Lower_exports.page_checked read facts with
          | Ok trapped -> print_endline (Printf.sprintf "page contract: kept (%d item stores' appends trap)" (List.length trapped))
          | Error refusal -> print_endline ("page contract: " ^ Wasm_lowering.Lower_refusals.text refusal))
  | _ -> prerr_endline "usage: kava_escapes <file.kava> [exports=a,b]"; exit 2
