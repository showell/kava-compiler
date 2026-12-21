let () =
  match Sys.argv with
  | [| _; folder; out |] ->
    let written = ref 0 and refused = ref 0 in
    List.iter
      (fun path ->
        let key = String.sub path (String.length folder + 1) (String.length path - String.length folder - 1) in
        let named = String.concat "__" (String.split_on_char '/' key) in
        match Oracle_texts.strip ~file:(Filename.basename path) (Corpus.read_source path) with
        | Strip_text js ->
          Out_channel.with_open_bin (Filename.concat out (named ^ ".js")) (fun oc -> Out_channel.output_string oc js);
          Out_channel.with_open_bin (Filename.concat out (named ^ ".js.digest")) (fun oc -> Out_channel.output_string oc (Digest.to_hex (Digest.string js)));
          incr written
        | Strip_refused line ->
          incr refused;
          Printf.printf "refused %s: %s" key line)
      (Corpus.programs folder ~marker:".wasm-run");
    Printf.printf "wasm strips: %d written, %d refused\n" !written !refused
  | _ ->
    Printf.eprintf "usage: %s <oracles/wasm/programs> <folder to write>\n" Sys.argv.(0);
    exit 2
