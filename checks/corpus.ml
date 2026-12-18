let layer_folders =
  [ ("oracles/middle/programs/", ""); ("oracles/wasm/programs/", ""); ("oracles/wasm/extra/", "wasm/plants/"); ("oracles/vm/programs/", "");
    ("oracles/front_end/inputs/", ""); ("oracles/programs-extra/expected/", "") ]

let split path =
  List.find_map
    (fun (folder, prefix) ->
      Option.map
        (fun i ->
          let root = String.sub path 0 i and rest = String.sub path (i + String.length folder) (String.length path - i - String.length folder) in
          (root, prefix ^ rest))
        (Roc.Rstr.find path folder 0))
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
  let cut ext = Option.map (fun i -> i + String.length ext) (Roc.Rstr.find base ext 0) in
  let ends = List.filter_map cut [ ".kava"; ".js"; ".program" ] in
  match List.sort compare ends with
  | [] -> None
  | e :: _ -> Some (Filename.concat dir (String.sub base 0 e))

let read_source path = In_channel.with_open_bin (source path) In_channel.input_all

let files_under ~suffix folder =
  let rec walk folder found =
    let entries = Sys.readdir folder in
    Array.sort compare entries;
    Array.fold_left
      (fun found entry ->
        let path = Filename.concat folder entry in
        if Sys.is_directory path then walk path found
        else if Filename.check_suffix entry suffix then path :: found
        else found)
      found entries
  in
  List.rev (walk folder [])

let programs folder ~marker = List.sort compare (List.rev_map (fun path -> Filename.chop_suffix path marker) (files_under ~suffix:marker folder))
