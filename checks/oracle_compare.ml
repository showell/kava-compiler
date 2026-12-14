(* Hand-written, not generated. Gate 3's compare, one for every oracle kind:
   each input under the oracle folder (every file whose name ends in `.js`)
   is printed by the port and compared byte for byte with the oracle beside
   it (`<input><suffix>`). It stops at the first file that differs, naming
   its first differing line (or the missing oracle), and says how many
   matched. First, it refuses a folder holding any other file (orphans). compare_resolved_trees gives it what to print; the token and
   unresolved-tree compares retired with their oracles (docs/GATES.md). *)

let rec inputs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then inputs path else if Filename.check_suffix name ".js" then [ path ] else [])

let read path = In_channel.with_open_bin path In_channel.input_all

(* Every file under [folder] that is neither an input nor an input's
   oracle (`<input><suffix>` beside it): an orphan, left by an input taken
   away or a name mistyped. *)
let orphans folder ~suffix =
  let rec all folder =
    Sys.readdir folder |> Array.to_list |> List.sort compare
    |> List.concat_map (fun name ->
           let path = Filename.concat folder name in
           if Sys.is_directory path then all path else [ path ])
  in
  List.filter
    (fun path ->
      not
        (Filename.check_suffix path ".js"
        || (Filename.check_suffix path suffix && Filename.check_suffix (Filename.chop_suffix path suffix) ".js"
           && Sys.file_exists (Filename.chop_suffix path suffix))))
    (all folder)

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

(* [what] names the kind in the report (`trees`), [suffix] the oracle's
   (`.tree`), [print] the port's output for a text. *)
let main ~what ~suffix ~print =
  match Sys.argv with
  | [| _; folder |] ->
    let all = inputs folder in
    let total = List.length all in
    (match orphans folder ~suffix with
     | [] -> ()
     | first :: _ as found ->
       Printf.printf "%s: %d files under %s are neither an input nor an input's oracle, the first %s\n" what (List.length found) folder first;
       exit 1);
    let rec compare_each matched = function
      | [] -> Printf.printf "%s: %d of %d match\n" what matched total
      | path :: rest -> (
        let oracle = path ^ suffix in
        if not (Sys.file_exists oracle) then begin
          Printf.printf "%s: %d of %d match; %s has no oracle %s\n" what matched total path oracle;
          exit 1
        end;
        (* A crash or a failed invariant prints as a line, so the compare
           names the input it came from. *)
        let got =
          try print (read path) with
          | Roc.Crash.Crash why -> "crash: " ^ why ^ "\n"
          | Invalid_argument why -> "invalid_arg: " ^ why ^ "\n"
        in
        match first_difference (read oracle) got with
        | None -> compare_each (matched + 1) rest
        | Some (line, expected, actual) ->
          Printf.printf "%s: %d of %d match; the first that differs is %s, line %d:\n  oracle: %s\n  port:   %s\n" what matched total
            oracle line expected actual;
          exit 1)
    in
    compare_each 0 all
  | _ ->
    Printf.eprintf "usage: %s <oracle folder>\n" Sys.argv.(0);
    exit 2
