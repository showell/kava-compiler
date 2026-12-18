let layer_folders =
  [ ("oracles/middle/programs/", ""); ("oracles/wasm/programs/", ""); ("oracles/wasm/extra/", "wasm/plants/"); ("oracles/vm/programs/", "");
    ("oracles/front_end/inputs/", ""); ("oracles/programs-extra/expected/", "") ]

let first_index text sub =
  let n = String.length text and m = String.length sub in
  let rec at i = if i + m > n then None else if String.sub text i m = sub then Some i else at (i + 1) in
  at 0

let split path =
  List.find_map
    (fun (folder, prefix) ->
      Option.map
        (fun i ->
          let root = String.sub path 0 i and rest = String.sub path (i + String.length folder) (String.length path - i - String.length folder) in
          (root, prefix ^ rest))
        (first_index path folder))
    layer_folders

let key path = match split path with Some (_, key) -> key | None -> invalid_arg ("Corpus.key: no layer's folder in " ^ path)

let source path =
  match split path with
  | None -> invalid_arg ("Corpus.source: no layer's folder in " ^ path)
  | Some (root, key) ->
    let tested = root ^ "test_programs/" ^ key in
    if Sys.file_exists path && not (Sys.is_directory path) then path
    else if Filename.check_suffix key ".kava.strip.js" then root ^ "oracles/middle/programs/" ^ key
    else if Sys.file_exists tested then tested
    else root ^ key

let stem path =
  let base = Filename.basename path and dir = Filename.dirname path in
  let cut ext = Option.map (fun i -> i + String.length ext) (first_index base ext) in
  let ends = List.filter_map cut [ ".kava"; ".js"; ".program" ] in
  match List.sort compare ends with
  | [] -> None
  | e :: _ -> Some (Filename.concat dir (String.sub base 0 e))

let read_source path = In_channel.with_open_bin (source path) In_channel.input_all

let programs folder ~marker =
  let rec walk found = function
    | [] -> found
    | dir :: rest ->
      let names = Sys.readdir dir |> Array.to_list in
      let found, dirs =
        List.fold_left
          (fun (found, dirs) name ->
            let path = Filename.concat dir name in
            if Sys.is_directory path then (found, path :: dirs)
            else if Filename.check_suffix name marker then (Filename.chop_suffix path marker :: found, dirs)
            else (found, dirs))
          (found, rest) names
      in
      walk found dirs
  in
  List.sort compare (walk [] [ folder ])
