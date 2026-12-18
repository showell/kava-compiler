(* Hand-written, not generated. Every output stem in the oracle layers'
   folders (Corpus.layer_folders) with its program's one source
   (Corpus.source), one `<stem>\t<source>` a line, sorted: the scripts'
   one way to find a program's source (the prelude's corpus_sources), so the
   rule lives in checks/corpus.ml alone. Run from the repository's root:

     corpus_sources.exe *)

(* Every stem [path] is an output of: its name cut after each .kava, .js or
   .program in it (a front-end text, x.kava.ExpectsAsCode.js.tree, is an
   output of x.kava and of the text x.kava.ExpectsAsCode.js). *)
let output_stems path =
  let base = Filename.basename path and dir = Filename.dirname path in
  let n = String.length base in
  let ends_at i ext = let m = String.length ext in i + m <= n && String.sub base i m = ext in
  let rec cuts i found =
    if i >= n then found
    else
      let found = List.fold_left (fun found ext -> if ends_at i ext && i + String.length ext < n then Filename.concat dir (String.sub base 0 (i + String.length ext)) :: found else found) found [ ".kava"; ".js"; ".program" ] in
      cuts (i + 1) found
  in
  cuts 0 []

let () =
  let stems = Hashtbl.create 8192 in
  let rec walk = function
    | [] -> ()
    | dir :: rest ->
      let dirs =
        Array.fold_left
          (fun dirs name ->
            let path = Filename.concat dir name in
            if Sys.is_directory path then path :: dirs
            else (
              List.iter (fun s -> Hashtbl.replace stems s ()) (output_stems path);
              dirs))
          rest (Sys.readdir dir)
      in
      walk dirs
  in
  List.iter
    (fun (folder, _) ->
      let folder = String.sub folder 0 (String.length folder - 1) in
      if Sys.file_exists folder then walk [ folder ])
    Corpus.layer_folders;
  Hashtbl.fold (fun s () found -> s :: found) stems []
  |> List.sort compare
  |> List.iter (fun s -> print_string (s ^ "\t" ^ Corpus.source s ^ "\n"))
