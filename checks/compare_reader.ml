(* Hand-written. The hand reader's gate (the design's step 4): for every
   program under oracles/middle/programs, the hand reader's facts printed
   in the `kava-reader 1` grammar (Oracle_texts.reader) against the
   program's `.reader` oracle, byte for byte.

     compare_reader.exe <oracles/middle/programs>

   A program whose output is the oracle's bytes matches; it is counted as
   read or refused by the oracle's own second line. Anything else differs,
   a reader that breaks (an exception) included, each named with its first
   differing line. It prints the counts and the first differences, and
   exits 1 when any program differs.

   Then the front end's blanked texts (Oracle_texts.blanked): every
   oracles/front_end/inputs/<program>.ExpectsAsCode.js and `.ExpectsCut.js`
   whose program is here, against the port's text, byte for byte; a
   program with the first and no second must have one text. Every such
   file under the front end must be a program's here, so the line counts
   them all: `blanked texts: N of M match; D differ`. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> Long_lists.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

let is_refusal oracle : bool = match String.split_on_char '\n' oracle with _ :: second :: _ -> String.length second >= 8 && String.sub second 0 8 = "refused\t" | _ -> false

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = programs folder in
    let read_count = ref 0 and refused_count = ref 0 and differing = ref [] in
    List.iter
      (fun path ->
        let oracle = read (path ^ ".reader") in
        let got =
          try Ok (Oracle_texts.reader ~file:(Filename.basename path) (read path)) with
          | Invalid_argument why | Failure why -> Error ("the reader broke: " ^ why)
          | Assert_failure (file, line, _) -> Error (Printf.sprintf "the reader broke: an assertion at %s:%d" file line)
          | Middle.Kava_reader.Crashed why -> Error ("the reader crashed: " ^ why)
        in
        match got with
        | Ok got when got = oracle -> if is_refusal oracle then incr refused_count else incr read_count
        | Ok got -> (
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) -> differing := (path, Printf.sprintf "line %d:\n    oracle: %s\n    hand:   %s" line expected actual) :: !differing
          | None -> differing := (path, "differs, but no line does") :: !differing)
        | Error why -> differing := (path, why) :: !differing)
      all;
    let differing = List.rev !differing in
    let matched = !read_count + !refused_count in
    Printf.printf "reader: %d of %d match (%d read, %d refused); %d differ\n" matched (List.length all) !read_count !refused_count (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 15 then Printf.printf "  %s, %s\n" path detail) differing;
    let front = Filename.concat (Filename.dirname (Filename.dirname folder)) "front_end/inputs" in
    let rec texts folder =
      Sys.readdir folder |> Array.to_list |> List.sort compare
      |> Long_lists.concat_map (fun name ->
             let path = Filename.concat folder name in
             if Sys.is_directory path then texts path
             else if Filename.check_suffix name ".kava.ExpectsAsCode.js" || Filename.check_suffix name ".kava.ExpectsCut.js" then [ path ]
             else [])
    in
    let total = List.length (texts front) in
    let blanked_matched = ref 0 and blanked_differ = ref [] in
    let blanked_differs path why = blanked_differ := (path, why) :: !blanked_differ in
    List.iter
      (fun path ->
        let relative = String.sub path (String.length folder + 1) (String.length path - String.length folder - 1) in
        let as_code_at = Filename.concat front (relative ^ ".ExpectsAsCode.js") and cut_at = Filename.concat front (relative ^ ".ExpectsCut.js") in
        if Sys.file_exists as_code_at then
          match Oracle_texts.blanked ~file:(Filename.basename path) (read path) with
          | exception e -> blanked_differs as_code_at ("the port broke: " ^ Printexc.to_string e)
          | Blanked_refused why -> blanked_differs as_code_at ("the port's reader refuses it: " ^ why)
          | Blanked_texts { as_code; cut } -> (
            if as_code = read as_code_at then incr blanked_matched else blanked_differs as_code_at "its text differs";
            match (cut, Sys.file_exists cut_at) with
            | Some cut, true -> if cut = read cut_at then incr blanked_matched else blanked_differs cut_at "its text differs"
            | None, false -> ()
            | Some _, false -> blanked_differs as_code_at "the port has a second text, ExpectsCut, the front end doesn't"
            | None, true -> blanked_differs cut_at "the port has one text"))
      all;
    let blanked_differ = List.rev !blanked_differ in
    Printf.printf "blanked texts: %d of %d match; %d differ\n" !blanked_matched total (List.length blanked_differ);
    List.iteri (fun i (path, detail) -> if i < 15 then Printf.printf "  %s, %s\n" path detail) blanked_differ;
    if differing <> [] || blanked_differ <> [] || !blanked_matched <> total then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs>\n" Sys.argv.(0);
    exit 2
