let comment_lines path =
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
  List.sort compare (List.rev_map (fun (_, (loc : Location.t)) -> loc.loc_start.pos_lnum) (Lexer.comments ()))

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    print_endline "no comments: no files given";
    exit 2
  | paths -> (
    let places =
      List.rev
        (List.fold_left
           (fun found path ->
             List.fold_left (fun found line -> Printf.sprintf "%s:%d" path line :: found) found (comment_lines path))
           [] paths)
    in
    match places with
    | [] -> print_endline "ok   no comments: no OCaml file holds a comment"
    | _ ->
      List.iter (fun place -> print_endline (place ^ ": a comment")) places;
      exit 1)
