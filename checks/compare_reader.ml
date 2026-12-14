(* Hand-written. The hand reader's gate (the design's step 4): for every
   program under oracles/middle/programs, the hand reader's facts printed
   in the `kava-reader 1` grammar (checks/reader_lines.ml) against the
   program's `.reader` oracle, byte for byte.

     compare_reader.exe <oracles/middle/programs>

   A program whose output is the oracle's bytes matches; it is counted as
   read or refused by the oracle's own second line. Anything else differs,
   a reader that breaks (an exception) included, each named with its first
   differing line. It prints the counts and the first differences, and
   exits 1 when any program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> Middle.Long_lists.concat_map (fun name ->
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
          try Ok (Reader_lines.lines ~file:(Filename.basename path) (read path)) with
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
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs>\n" Sys.argv.(0);
    exit 2
