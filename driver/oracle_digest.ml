(* Hand-written, not generated. The digest of an oracle folder, which
   scripts/refresh_oracles.shale writes into oracles/MANIFEST and gate 3
   checks, so a hand edit to any input or oracle (or a file added or taken
   away) fails the gate.

     oracle_digest.exe <folder>

   It prints one line, `files <n> digest <hex>`: the number of files under
   the folder, and the MD5 of each file's path (from the folder) and bytes,
   in path order. *)

let rec files folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then files path else [ path ])

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = files folder in
    let each path =
      let relative = String.sub path (String.length folder + 1) (String.length path - String.length folder - 1) in
      Digest.to_hex (Digest.string (relative ^ "\000" ^ Oracle_compare.read path))
    in
    let digest = Digest.to_hex (Digest.string (String.concat "\n" (List.map each all))) in
    Printf.printf "files %d digest %s\n" (List.length all) digest
  | _ ->
    prerr_endline "usage: oracle_digest.exe <folder>";
    exit 2
