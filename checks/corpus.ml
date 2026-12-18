(* The corpus: each program stored once (Steve 12-18: "Information should
   live in only one place"). A program's key is its path under an oracle
   layer's folder (kava/tests/x.kava, js/tests/y.js,
   benchmark_kava_programs/city.kava). Its source is test_programs/<key>,
   or, for a program the repository keeps for another role (a benchmark the
   races run), <key> itself at the repository's root. A layer's folder holds
   the program's outputs only, each at <layer folder>/<key><suffix>, so a
   compare names a program by that path, its outputs' stem. *)

(* The oracle layers' folders, each holding outputs keyed by program, and
   the prefix a program's key takes there: a wasm plant's outputs
   (oracles/wasm/extra/<name>) are keyed wasm/plants/<name>. *)
let layer_folders =
  [ ("oracles/middle/programs/", ""); ("oracles/wasm/programs/", ""); ("oracles/wasm/extra/", "wasm/plants/"); ("oracles/vm/programs/", "");
    ("oracles/front_end/inputs/", ""); ("oracles/programs-extra/expected/", "") ]

let first_index text sub =
  let n = String.length text and m = String.length sub in
  let rec at i = if i + m > n then None else if String.sub text i m = sub then Some i else at (i + 1) in
  at 0

(* [path], a program's outputs' stem, split at its layer's folder: the
   repository's root as the caller names it ("" from the root, "../" from a
   test's folder) and the key. *)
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

(* The file holding the program whose outputs' stem is [path]. Two inputs
   are another output, read where it is: a text the front end holds of a
   middle program (`<program>.kava.ExpectsAsCode.js`, `.ExpectsCut.js`),
   kept in its layer's folder, so [path] itself; and a VM input that is a
   middle program's strip (`<key>.kava.strip.js`), the middle's output. *)
let source path =
  match split path with
  | None -> invalid_arg ("Corpus.source: no layer's folder in " ^ path)
  | Some (root, key) ->
    let tested = root ^ "test_programs/" ^ key in
    if Sys.file_exists path && not (Sys.is_directory path) then path
    else if Filename.check_suffix key ".kava.strip.js" then root ^ "oracles/middle/programs/" ^ key
    else if Sys.file_exists tested then tested
    else root ^ key

(* The stem of an output's [path]: through the first .kava, .js or .program
   of its file's name, or None. *)
let stem path =
  let base = Filename.basename path and dir = Filename.dirname path in
  let cut ext = Option.map (fun i -> i + String.length ext) (first_index base ext) in
  let ends = List.filter_map cut [ ".kava"; ".js"; ".program" ] in
  match List.sort compare ends with
  | [] -> None
  | e :: _ -> Some (Filename.concat dir (String.sub base 0 e))

let read_source path = In_channel.with_open_bin (source path) In_channel.input_all

(* Every program of the layer under [folder]: one stem for each output named
   <stem><marker> (the output every program of the layer has), sorted. The
   walk keeps its own stack of folders. *)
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
