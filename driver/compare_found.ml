(* Hand-written, not generated. The middle's compare for its unit U3, the
   ownership rules (docs/MIDDLE.md): every program under
   oracles/middle/programs, read by the transpiled steps of
   KavaProgram.read up to the ownership rules' `found_in` that the port has
   (U1+U2's reader, U3's tree, expects and found, on
   compiler/kava_tokens.ml's tokens and the Roc-shaped tree), printed in
   the `kava-found 1` format (docs/MIDDLE.md, section 3), and compared byte
   for byte with its `<program>.found` oracle.

     compare_found.exe <oracles/middle/programs>

   The steps not ported yet are U4's (KavaRules: claims, ghosts, defaults,
   math, searches, builtins). So, first, a run that breaks (an exception:
   a Crash, a Fault escaping, an Invalid_argument) differs, whatever the
   oracle says. Then every program falls in one kind, every one counted:

   - match: the port's lines are the oracle's (a Found, or a refusal by a
     step the port has: tokens, reader, tree, expects, found). An oracle
     Found means no U4 step refused, so the port's skipping them changes
     nothing; a refusal at tree, expects or found means the U4 steps
     before it passed;
   - later layer: the oracle refuses at one of U4's steps, which the port
     doesn't run, so its lines are not compared;
   - differs: anything else, each named with its first differing line.

   It prints the counts and the first differences, and exits 1 when any
   program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* The steps of KavaProgram.read up to found_in that U4 makes, which the
   port doesn't run yet (oracles/roc/FoundLines.roc's Step). *)
let later_steps = [ "claims"; "ghosts"; "defaults"; "math"; "searches"; "builtins" ]

let refusal_lines step (fault : Lexer.fault) =
  Printf.sprintf "kava-found 1\nrefused\t%s\t%d\t%d\t%s\n" step fault.position.line fault.position.column fault.why

let place_lines ~heading ~item places =
  let numbered = List.mapi (fun i (p : Lexer.source_position) -> Printf.sprintf "%s\t%d\t%d\t%d\n" item i p.line p.column) (Roc.Rlist.to_list places) in
  Printf.sprintf "%s\t%d\n%s" heading (Roc.Rlist.len places) (String.concat "" numbered)

(* FoundLines.roc's found_lines. *)
let found_lines (found : Kava_ownership.found) =
  let append i (a : Kava_ownership_types.append) =
    Printf.sprintf "append\t%d\t%d\t%d\t%d\t%d\t%s\n" i a.name.line a.name.column a.operator.line a.operator.column
      (match a.form with Plus -> "Plus" | Plus_assign -> "PlusAssign")
  in
  String.concat ""
    [ "kava-found 1\n";
      place_lines ~heading:"moves" ~item:"move" found.moves;
      Printf.sprintf "appends\t%d\n" (Roc.Rlist.len found.appends);
      String.concat "" (List.mapi append (Roc.Rlist.to_list found.appends));
      place_lines ~heading:"takes" ~item:"take" found.takes;
      place_lines ~heading:"take-calls" ~item:"take-call" found.take_calls ]

(* The port's `kava-found 1` lines of [text], as FoundLines.roc's found_of
   runs its steps, U4's left out; or how the run broke. *)
let port_found_lines ~file text : (string, string) result =
  try
    match Kava_tokens.spanned_tokens text with
    | Error fault -> Ok (refusal_lines "tokens" fault)
    | Ok tokens -> (
      let src = Roc.Rlist.of_list (List.init (String.length text) (fun i -> Char.code text.[i])) in
      match Kava_reader.program { src; tokens; file; contracts = Proved } with
      | Error fault -> Ok (refusal_lines "reader" fault)
      | Ok reader -> (
        match Kava_ownership.tree_of reader Expects_as_code with
        | Error fault -> Ok (refusal_lines "tree" fault)
        | Ok tree -> (
          match Kava_ownership_expects.expects_read_only reader with
          | Error fault -> Ok (refusal_lines "expects" fault)
          | Ok () -> (
            match Kava_ownership.found_in reader tree with
            | Error fault -> Ok (refusal_lines "found" fault)
            | Ok found -> Ok (found_lines found)))))
  with e -> Error (Printexc.to_string e)

(* The step a refusal oracle names, if it is one. *)
let oracle_step oracle =
  match String.split_on_char '\n' oracle with
  | _ :: refusal :: _ -> (match String.split_on_char '\t' refusal with "refused" :: step :: _ -> Some step | _ -> None)
  | _ -> None

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = programs folder in
    let found_matched = ref 0 and refusals_matched = ref 0 and later_layer = ref 0 and differing = ref [] in
    List.iter
      (fun path ->
        let oracle = read (path ^ ".found") in
        let step = oracle_step oracle in
        match port_found_lines ~file:(Filename.basename path) (read path) with
        | Error why -> differing := (path, "the run broke: " ^ why) :: !differing
        | Ok _ when (match step with Some s -> List.mem s later_steps | None -> false) -> incr later_layer
        | Ok got when got = oracle -> if step = None then incr found_matched else incr refusals_matched
        | Ok got -> (
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) ->
            differing := (path, Printf.sprintf "line %d:\n    oracle: %s\n    port:   %s" line expected actual) :: !differing
          | None -> differing := (path, "differs, but no line does (a line break)") :: !differing))
      all;
    let differing = List.rev !differing in
    Printf.printf "found: %d of %d match (%d Founds, %d refusals); %d refused by a later layer (U4's steps), not compared; %d differ\n"
      (!found_matched + !refusals_matched) (List.length all) !found_matched !refusals_matched !later_layer (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs>\n" Sys.argv.(0);
    exit 2
