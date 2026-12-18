(* Hand-written, not generated. Gate 3's compare, one for every oracle kind:
   each input of the oracle folder (each `<stem><suffix>` oracle there, its
   text the program's one source, Corpus) is printed by the port and
   compared byte for byte with that oracle. It stops at the first file that
   differs, naming its first differing line, and says how many matched.
   First, it refuses a folder holding any other file (orphans). compare_resolved_trees gives it what to print; the token and
   unresolved-tree compares retired with their oracles (docs/GATES.md). *)

(* Every input of a layer's folder of outputs, by its outputs' stem: one for
   each oracle named <stem><suffix> (`.tree` for the front end), sorted. Its
   text is [text]'s: the program's one source (Corpus), or the text itself
   where the front end keeps one of a middle program's. *)
let inputs ~suffix folder =
  let rec walk folder =
    Sys.readdir folder |> Array.to_list |> List.sort compare
    |> List.concat_map (fun name ->
           let path = Filename.concat folder name in
           if Sys.is_directory path then walk path else if Filename.check_suffix name suffix then [ Filename.chop_suffix path suffix ] else [])
  in
  List.sort compare (walk folder)

let read path = In_channel.with_open_bin path In_channel.input_all

(* The text of the input whose outputs' stem is [stem]. *)
let text stem = read (Corpus.source stem)

(* A text the front end keeps of a middle program, an input itself. *)
let is_kept_text path : bool = Filename.check_suffix path ".ExpectsAsCode.js" || Filename.check_suffix path ".ExpectsCut.js"

(* Every file under [folder] that is neither an input's oracle
   (`<stem><suffix>`, its stem's text found) nor a kept text with its
   oracle beside it: an orphan, left by an input taken away or a name
   mistyped. *)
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
        ((Filename.check_suffix path suffix && Sys.file_exists (Corpus.source (Filename.chop_suffix path suffix)))
        || (is_kept_text path && Sys.file_exists (path ^ suffix))))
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

(* oracles/vm/goldens.txt's lines, its one reading: each sample's name,
   frames, keys and clicks (`-` for no keys), as the VM refresh reads them.
   checks/compare_vm.ml and checks/compare_programs.ml share it. *)
let parsed_goldens text =
  String.split_on_char '\n' text
  |> List.filter (fun l -> String.trim l <> "")
  |> List.rev_map (fun l ->
         match List.filter (( <> ) "") (String.split_on_char ' ' l) with
         | name :: frames :: rest ->
           let keys = match rest with k :: _ when k <> "-" -> k | _ -> "" in
           let clicks = match rest with _ :: c :: _ -> c | _ -> "" in
           (name, (frames, keys, clicks))
         | _ -> failwith ("goldens.txt: `" ^ l ^ "` is not `<name> <frames> [<keys>|-] [<clicks>]`"))
  |> List.rev

(* js-canvas's arguments for the canvas input at [path], whose text is
   [src], as the refresh gave them: a sample's from [goldens] (the keys
   when keys or clicks are given, the clicks when they are), a rail's
   (js/tests/canvas_rails) 3 frames alone. *)
let canvas_arguments goldens ~path src =
  let name = Filename.remove_extension (Filename.basename path) in
  if Filename.basename (Filename.dirname path) = "canvas_rails" then [ "3"; src ]
  else
    match List.assoc_opt name goldens with
    | Some (frames, "", "") -> [ frames; src ]
    | Some (frames, keys, "") -> [ frames; src; keys ]
    | Some (frames, keys, clicks) -> [ frames; src; keys; clicks ]
    | None -> failwith (path ^ " is named in no line of goldens.txt")

(* [what] names the kind in the report (`trees`), [suffix] the oracle's
   (`.tree`), [print] the port's output for a text. *)
let main ~what ~suffix ~print =
  match Sys.argv with
  | [| _; folder |] ->
    let all = inputs ~suffix folder in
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
        (* A crash or a failed invariant prints as a line, so the compare
           names the input it came from. *)
        let got =
          try print (text path) with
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

(* Each program's outcome held one line a program, `<path>\t<outcome>`, in
   [held]: the kind a compare sorted it into (read, refused at typing, a
   later layer's, ...). Steve 12-18: "Each test should just pass or fail.
   It should assert a fact or facts about the world", so a compare holds
   each program's own outcome, never a tally of them: a program that moves
   is named. Gives a line for each program whose outcome is not the held one
   (new, moved or gone) and the path of a file holding this run's list, to
   see or to take as [held]. *)
let outcomes_moved ?(take = false) ~held (outcomes : (string * string) list) : string list * string =
  let now = List.sort compare outcomes in
  (* [take]: this run's list written as [held], the deliberate move. *)
  let written = if take then held else Filename.temp_file "outcomes" ".txt" in
  Out_channel.with_open_bin written (fun channel -> List.iter (fun (path, outcome) -> output_string channel (path ^ "\t" ^ outcome ^ "\n")) now);
  let table = Hashtbl.create 2048 in
  if (not take) && Sys.file_exists held then
    List.iter
      (fun line -> match String.index_opt line '\t' with Some i -> Hashtbl.replace table (String.sub line 0 i) (String.sub line (i + 1) (String.length line - i - 1)) | None -> ())
      (String.split_on_char '\n' (read held));
  let seen = Hashtbl.create 2048 in
  let moved =
    List.filter_map
      (fun (path, outcome) ->
        Hashtbl.replace seen path ();
        match Hashtbl.find_opt table path with
        | Some was when was = outcome -> None
        | Some was -> Some (Printf.sprintf "%s: held %s, now %s" path was outcome)
        | None -> Some (Printf.sprintf "%s: new, now %s" path outcome))
      now
  in
  let moved = if take then [] else moved in
  let gone = Hashtbl.fold (fun path was found -> if Hashtbl.mem seen path then found else Printf.sprintf "%s: held %s, now gone" path was :: found) table [] in
  (List.rev_append (List.rev moved) (List.sort compare gone), written)
