(* Hand-written, not generated. The digest of the oracle folders, which
   scripts/refresh_oracles.shale writes into oracles/front_end/MANIFEST and gate 3
   checks, so a hand edit to any input or oracle (or a file added or taken
   away) fails the gate. Given oracles/front_end/extra too, it covers the hand-written
   inputs the refresh copies: one edited and not refreshed fails it.

     oracle_digest.exe <folder>...

   It prints one line, `files <n> under <folder>, ...; digest <hex>`: each
   folder's count of files, and the MD5 of each file's path (as given, a
   trailing `/` dropped) and bytes, the folders in the order given and
   each one's files in path order. *)

let rec files folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then files path else [ path ])

(* [folder] without its trailing slashes, so `oracles/front_end/inputs/` and
   `oracles/front_end/inputs` name the same paths. *)
let rec plain folder =
  if String.length folder > 1 && folder.[String.length folder - 1] = '/' then plain (String.sub folder 0 (String.length folder - 1)) else folder

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let folders = Long_lists.map plain folders in
    let each path = Digest.to_hex (Digest.string (path ^ "\000" ^ Oracle_compare.read path)) in
    let listed = Long_lists.map (fun folder -> (folder, files folder)) folders in
    let digest = Digest.to_hex (Digest.string (String.concat "\n" (List.concat_map (fun (_, paths) -> Long_lists.map each paths) listed))) in
    let counts = Long_lists.map (fun (folder, paths) -> Printf.sprintf "%d under %s" (List.length paths) folder) listed in
    Printf.printf "files %s; digest %s\n" (String.concat ", " counts) digest
  | _ ->
    prerr_endline "usage: oracle_digest.exe <folder>...";
    exit 2
