(* Hand-written, not generated. Gate 3 for the unresolved trees: each input under the
   oracle folder (every file whose name ends in `.js`) is parsed and
   printed by the port (AstLines.unresolved_lines_of, as kava's
   tree-unresolved mode does), and compared byte for byte with
   the `<input>.tree-unresolved` oracle beside it. It stops at the first file that
   differs, naming its first differing line, and says how many matched.

     compare_trees.exe <oracle folder> *)

let rec inputs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then inputs path else if Filename.check_suffix name ".js" then [ path ] else [])

let read path = In_channel.with_open_bin path In_channel.input_all

(* The first line where two texts differ, 1-based, with each side's line. *)
let first_difference expected got =
  let expected = String.split_on_char '\n' expected and got = String.split_on_char '\n' got in
  let rec walk n e g =
    match (e, g) with
    | [], [] -> None
    | x :: e, y :: g when x = y -> walk (n + 1) e g
    | x :: _, y :: _ -> Some (n, x, y)
    | x :: _, [] -> Some (n, x, "(the port's output ends)")
    | [], y :: _ -> Some (n, "(the oracle ends)", y)
  in
  walk 1 expected got

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = inputs folder in
    let total = List.length all in
    let rec compare_from matched = function
      | [] -> Printf.printf "trees: %d of %d match\n" matched total
      | path :: rest -> (
        let got = try Ast_lines.unresolved_lines_of (read path) with Roc.Crash.Crash why -> "crash: " ^ why ^ "\n" in
        match first_difference (read (path ^ ".tree-unresolved")) got with
        | None -> compare_from (matched + 1) rest
        | Some (line, expected, actual) ->
          Printf.printf "trees: %d of %d match; the first that differs is %s.tree-unresolved, line %d:\n  oracle: %s\n  port:   %s\n"
            matched total path line expected actual;
          exit 1)
    in
    compare_from 0 all
  | _ ->
    prerr_endline "usage: compare_trees.exe <oracle folder>";
    exit 2
