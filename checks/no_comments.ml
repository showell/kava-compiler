let debt_marker (text : string) : string option =
  let text = String.trim text in
  match String.index_opt text ':' with
  | Some colon when colon > 6 && String.starts_with ~prefix:"debt q" text && String.trim (String.sub text (colon + 1) (String.length text - colon - 1)) <> "" ->
      let id = String.sub text 5 (colon - 5) in
      if String.for_all (fun c -> c >= '0' && c <= '9') (String.sub id 1 (String.length id - 1)) then Some id else None
  | _ -> None

let file_comments path =
  let text = In_channel.with_open_bin path In_channel.input_all in
  Lexer.init ();
  Lexer.handle_docstrings := false;
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf path;
  let rec drain () =
    match Lexer.token lexbuf with
    | Parser.EOF -> ()
    | _ -> drain ()
  in
  drain ();
  List.sort compare (List.rev_map (fun (body, (loc : Location.t)) -> (loc.loc_start.pos_lnum, debt_marker body)) (Lexer.comments ()))

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    print_endline "no comments: no files given";
    exit 2
  | paths -> (
    let found =
      List.rev
        (List.fold_left
           (fun found path -> List.fold_left (fun found (line, marker) -> (Printf.sprintf "%s:%d" path line, marker) :: found) found (file_comments path))
           [] paths)
    in
    let markers = List.filter_map (fun (place, marker) -> Option.map (fun id -> (id, place)) marker) found in
    let plain = List.filter_map (fun (place, marker) -> if marker = None then Some place else None) found in
    List.iter (fun (id, place) -> Printf.printf "debt %s %s\n" id place) markers;
    match plain with
    | [] -> Printf.printf "ok   no comments: no OCaml file holds a comment but %d debt markers\n" (List.length markers)
    | _ ->
      List.iter (fun place -> print_endline (place ^ ": a comment")) plain;
      exit 1)
