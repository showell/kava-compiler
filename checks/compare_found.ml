(* Hand-written, not generated. The middle's compare for its unit U3, the
   ownership rules (docs/MIDDLE.md): every program under
   oracles/middle/programs, read by the hand middle's steps of
   KavaProgram.read up to the ownership rules' found (the tokens and the
   reader, Middle.Kava_reader; the tree, Middle.Ownership.parse_blanked;
   the expects, Middle.Expects_read_only; and the found,
   Middle.Ownership.found), printed in the `kava-found 1` format
   (docs/MIDDLE.md, section 3), and compared byte for byte with its
   `<program>.found` oracle.

     compare_found.exe <oracles/middle/programs> <steps>

   <steps> is the format's steps in KavaProgram.read's order, comma
   separated: gates.shale passes scripts/found_format.shale's FOUND_STEPS,
   their one home (the middle oracles gate holds FoundLines.roc's Step to
   it). The steps the port runs are [ported_steps] below; the rest, not
   ported yet, are U4's (KavaRules: claims, ghosts, defaults, math,
   searches, builtins). So, first, a run that breaks (an exception: a
   Crash, a Fault escaping, an Invalid_argument) differs, whatever the
   oracle says. Then every program falls in one kind, every one counted:

   - match: the port's lines are the oracle's (a Found, or a refusal by a
     step the port has: tokens, reader, tree, expects, found). An oracle
     Found means no U4 step refused, so the port's skipping them changes
     nothing; a refusal at tree, expects or found means the U4 steps
     before it passed;
   - later layer: the oracle refuses at one of U4's steps, which the port
     doesn't run, and the port's own answer agrees with that as far as it
     can: a Found, or a refusal at a step after the oracle's. Its lines
     are not compared;
   - differs: anything else, each named with its first differing line; a
     later-layer oracle the port refuses at a step before the oracle's
     (kava passed that step) differs too, named with both steps.

   It prints the counts and the first differences, and exits 1 when any
   program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* The steps port_found_lines runs, each a step of the format; the others,
   U4's, the port doesn't run yet. *)
let ported_steps = [ "tokens"; "reader"; "tree"; "expects"; "found" ]

(* [step]'s place in [order], the format's steps in KavaProgram.read's order. *)
let rank order step =
  let rec go i = function [] -> None | s :: rest -> if s = step then Some i else go (i + 1) rest in
  go 0 order

let refusal_lines (refusal : Middle.Refusal.t) =
  Printf.sprintf "kava-found 1\nrefused\t%s\t%d\t%d\t%s\n" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column
    refusal.why

let place_lines ~heading ~item (places : Lexer.source_position list) =
  let numbered = Long_lists.mapi (fun i (p : Lexer.source_position) -> Printf.sprintf "%s\t%d\t%d\t%d\n" item i p.line p.column) places in
  Printf.sprintf "%s\t%d\n%s" heading (List.length places) (String.concat "" numbered)

(* FoundLines.roc's found_lines. An append's form is the Roc's: `PlusAssign`
   for `s += e`, whose name and operator share the target's place, and
   `Plus` for `s = s + e` (Middle.Ownership_facts.append says why). *)
let found_lines (found : Middle.Ownership_facts.found) =
  let append i (a : Middle.Ownership_facts.append) =
    let form = if a.name.line = a.operator.line && a.name.column = a.operator.column then "PlusAssign" else "Plus" in
    Printf.sprintf "append\t%d\t%d\t%d\t%d\t%d\t%s\n" i a.name.line a.name.column a.operator.line a.operator.column form
  in
  String.concat ""
    [ "kava-found 1\n";
      place_lines ~heading:"moves" ~item:"move" found.moves;
      Printf.sprintf "appends\t%d\n" (List.length found.appends);
      String.concat "" (Long_lists.mapi append found.appends);
      place_lines ~heading:"takes" ~item:"take" (Long_lists.map (fun (t : Middle.Ownership_facts.take) -> t.dot) found.takes);
      place_lines ~heading:"take-calls" ~item:"take-call" (Long_lists.map (fun (t : Middle.Ownership_facts.take) -> t.call) found.takes) ]

(* The hand middle's `kava-found 1` lines of [text], as FoundLines.roc's
   found_of runs its steps, U4's left out; or how the run broke. *)
let port_found_lines ~file text : (string, string) result =
  try
    match Middle.Kava_reader.read ~file text with
    | Error refusal -> Ok (refusal_lines refusal)
    | Ok reader -> (
      match Middle.Ownership.parse_blanked reader Expects_as_code with
      | Error refusal -> Ok (refusal_lines refusal)
      | Ok tree -> (
        match Middle.Expects_read_only.expects_read_only reader tree.tree with
        | Error refusal -> Ok (refusal_lines refusal)
        | Ok () -> (
          match Middle.Ownership.found reader tree with
          | Error refusal -> Ok (refusal_lines refusal)
          | Ok found -> Ok (found_lines found))))
  with e -> Error (Printexc.to_string e)

(* The step a refusal oracle names, if it is one. *)
let oracle_step oracle =
  match String.split_on_char '\n' oracle with
  | _ :: refusal :: _ -> (match String.split_on_char '\t' refusal with "refused" :: step :: _ -> Some step | _ -> None)
  | _ -> None

let () =
  match Sys.argv with
  | [| _; folder; steps |] ->
    let order = String.split_on_char ',' steps in
    (match List.filter (fun s -> rank order s = None) ported_steps with
     | [] -> ()
     | missing ->
       Printf.printf "found: the port runs %s, which the steps given (%s) don't name\n" (String.concat ", " missing) steps;
       exit 2);
    let later_steps = List.filter (fun s -> not (List.mem s ported_steps)) order in
    let all = programs folder in
    let found_matched = ref 0 and refusals_matched = ref 0 and later_layer = ref 0 and differing = ref [] in
    List.iter
      (fun path ->
        let oracle = read (path ^ ".found") in
        let step = oracle_step oracle in
        match port_found_lines ~file:(Filename.basename path) (read path) with
        | Error why -> differing := (path, "the run broke: " ^ why) :: !differing
        | Ok got when (match step with Some s -> List.mem s later_steps | None -> false) -> (
          (* kava passed every step before the oracle's, so a port refusing
             at one of those differs; a Found, or a refusal after the
             oracle's step, is what a port without U4's steps gives. *)
          let oracle_at = Option.get step in
          match oracle_step got with
          | Some port_at when rank order port_at < rank order oracle_at ->
            differing :=
              (path, Printf.sprintf "the port refuses at %s, before the oracle's %s, which kava reached:\n    port:   %s" port_at oracle_at
                 (List.nth (String.split_on_char '\n' got) 1))
              :: !differing
          | _ -> incr later_layer)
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
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated>\n" Sys.argv.(0);
    exit 2
