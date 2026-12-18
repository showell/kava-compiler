(* Hand-written, not generated. The one-copy check (Steve 12-18:
   "Information should live in only one place"): the facts that make each
   program live once in the repository, read from its files.

     one_copy.exe            (from the repository's root)

   - One copy: no two program files (a .kava, .js or .roc that is not a
     derived output: .strip.js, .checked.js, .ExpectsAsCode.js,
     .ExpectsCut.js) hold the same bytes.
   - Outputs only: no program file is under oracles/.
   - No links: no file has a second name, a symbolic link (Steve 12-18:
     "We should try to avoid symlinks"); a link is not followed.
   - Outputs resolve: every file in a layer's folder (Corpus.layer_folders)
     is an output of a program, <stem><suffix> with <stem> ending .kava,
     .js or .program, and Corpus.source finds that program's file.
   - Programs run: every wasm plant (test_programs/wasm/plants/<name>) has
     its run, oracles/wasm/extra/<name>.wasm-run, and every benchmark
     (benchmark_kava_programs/<name>) its
     oracles/wasm/programs/benchmark_kava_programs/<name>.wasm-run: a
     program with none would be compiled by nothing.
   - Paths named exist: every path under oracles/, test_programs/ or
     benchmark_kava_programs/ ending .kava or .js that a script, check,
     test, doc or oracle list names is a file, or a program's outputs' stem
     in a layer's folder whose program Corpus.source finds. A path a script builds is not
     read here; the gates run those scripts.

   It prints each broken fact's files, one a line, then
   `ONE COPY: holds` or `ONE COPY: broken`, and exits 1 when broken. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let broken = ref []
let break fact path = broken := (fact, path) :: !broken

let skipped_dirs = [ "_build"; ".git"; "node_modules"; "_opam" ]

(* Every file under [dir], its path from the root; the walk keeps its own
   stack of folders. *)
let files_under dir =
  let rec walk found = function
    | [] -> found
    | d :: rest ->
      let found, dirs =
        Array.fold_left
          (fun (found, dirs) name ->
            let path = if d = "." then name else Filename.concat d name in
            (* A symbolic link gives a file a second name, the same smell as a
               copy (Steve 12-18: "We should try to avoid symlinks"): broken,
               and not followed. *)
            if (Unix.lstat path).st_kind = Unix.S_LNK then (break "no links" (path ^ " is a symbolic link"); (found, dirs))
            else if Sys.is_directory path then (found, if List.mem name skipped_dirs then dirs else path :: dirs)
            else (path :: found, dirs))
          (found, rest) (Sys.readdir d)
      in
      walk found dirs
  in
  List.sort compare (walk [] [ dir ])

let derived_suffixes = [ ".strip.js"; ".checked.js"; ".ExpectsAsCode.js"; ".ExpectsCut.js" ]

let is_program path : bool =
  (Filename.check_suffix path ".kava" || Filename.check_suffix path ".js" || Filename.check_suffix path ".roc" || Filename.check_suffix path ".program")
  && not (List.exists (Filename.check_suffix path) derived_suffixes)

let starts_with s prefix = String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix


let one_copy programs =
  let seen = Hashtbl.create 4096 in
  List.iter
    (fun path ->
      let digest = Digest.string (read path) in
      match Hashtbl.find_opt seen digest with
      | Some first -> break "one copy" (path ^ " holds the bytes of " ^ first)
      | None -> Hashtbl.add seen digest path)
    programs

let outputs_only programs = List.iter (fun path -> if starts_with path "oracles/" then break "outputs only" path) programs

(* The stem of an output's [path]: through the first .kava, .js or .program
   of its file's name, or None. *)
let stem path =
  let base = Filename.basename path and dir = Filename.dirname path in
  let cut ext = Option.map (fun i -> i + String.length ext) (Corpus.first_index base ext) in
  let ends = List.filter_map cut [ ".kava"; ".js"; ".program" ] in
  match List.sort compare ends with
  | [] -> None
  | e :: _ -> Some (Filename.concat dir (String.sub base 0 e))

let outputs_resolve all =
  List.iter
    (fun (folder, _) ->
      List.iter
        (fun path ->
          if starts_with path folder && not (is_program path) then
            match stem path with
            | None -> break "outputs resolve" (path ^ " is no program's output")
            | Some s -> if not (Sys.file_exists (Corpus.source s)) then break "outputs resolve" (path ^ ": no program at " ^ Corpus.source s))
        all)
    Corpus.layer_folders

let programs_run all =
  let expect path run = if not (Sys.file_exists run) then break "programs run" (path ^ " has no " ^ run) in
  List.iter
    (fun path ->
      if starts_with path "test_programs/wasm/plants/" then expect path ("oracles/wasm/extra/" ^ Filename.basename path ^ ".wasm-run")
      else if starts_with path "benchmark_kava_programs/" && Filename.check_suffix path ".kava" then
        expect path ("oracles/wasm/programs/" ^ path ^ ".wasm-run"))
    all

let path_char c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | '/' | '-' -> true | _ -> false

(* The paths [text] names under the corpus's folders, ending .kava or .js. *)
let named_paths text =
  let n = String.length text in
  let rec from i found =
    if i >= n then found
    else if path_char text.[i] && (i = 0 || not (path_char text.[i - 1])) then (
      let j = ref i in
      while !j < n && path_char text.[!j] do incr j done;
      let word = String.sub text i (!j - i) in
      let word = if Filename.check_suffix word "." then String.sub word 0 (String.length word - 1) else word in
      let named =
        List.exists (starts_with word) [ "oracles/"; "test_programs/"; "benchmark_kava_programs/" ]
        && (Filename.check_suffix word ".kava" || Filename.check_suffix word ".js")
      in
      from !j (if named then word :: found else found))
    else from (i + 1) found
  in
  from 0 []

let text_suffixes = [ ".ml"; ".mli"; ".shale"; ".md"; ".mjs"; ".txt" ]

let names_paths path =
  let base = Filename.basename path in
  (not (starts_with path "test_programs/"))
  && (List.exists (Filename.check_suffix path) text_suffixes || List.mem base [ "dune"; "MANIFEST"; "PROGRAMS"; "DECLARED" ])

let names_something path =
  Sys.file_exists path || (Option.is_some (Corpus.split path) && Sys.file_exists (Corpus.source path))

let paths_named_exist all =
  List.iter
    (fun path ->
      if names_paths path then
        List.iter (fun named -> if not (names_something named) then break "paths named exist" (path ^ " names " ^ named)) (List.sort_uniq compare (named_paths (read path))))
    all

let () =
  let all = files_under "." in
  let programs = List.filter is_program all in
  one_copy programs;
  outputs_only programs;
  outputs_resolve all;
  programs_run all;
  paths_named_exist all;
  List.iter (fun (fact, detail) -> print_endline (fact ^ ": " ^ detail)) (List.rev !broken);
  if !broken = [] then print_endline "ONE COPY: holds"
  else (
    print_endline "ONE COPY: broken";
    exit 1)
