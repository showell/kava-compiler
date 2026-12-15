(* Hand-written, not generated. The middle's compare for its unit U3, the
   ownership rules (docs/MIDDLE.md): every program under
   oracles/middle/programs, read by the hand middle's steps of
   KavaProgram.read up to the ownership rules' found (Middle.Kava_program,
   the one home of their order), printed in the `kava-found 1` format
   (docs/MIDDLE.md, section 3), and compared byte for byte with its
   `<program>.found` oracle.

     compare_found.exe <oracles/middle/programs> <steps> <oracles/middle/divergences.txt>

   <steps> is the format's steps in KavaProgram.read's order, comma
   separated: gates.shale passes scripts/found_format.shale's FOUND_STEPS,
   their one home (the middle oracles gate holds FoundLines.roc's Step to
   it). The steps the port runs are [ported_steps] below: since U4, every
   step of the format, so no program is a later layer's, and the summary
   line drops the later layer's step names. So, first, a run that breaks (an exception: a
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
   - differs as listed: a program the divergences list names, where the
     port departs from the Roc on purpose (the owner's call, its reason in
     the list): the port's lines are the listed outcome, not the oracle's.
     A listed program whose port matches the oracle again, or gives
     anything but its listed outcome, differs, and so does an entry naming
     no program; a program listed twice stops the compare. An entry whose
     listed step is past the format's steps (a `kava-proved 1` step) is
     the proved compare's (checks/compare_proved.ml), and this compare
     holds its program to its oracle as any other;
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
let ported_steps = [ "tokens"; "reader"; "claims"; "ghosts"; "tree"; "expects"; "defaults"; "math"; "searches"; "builtins"; "found" ]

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
  try match Middle.Kava_program.owned ~file text with Error refusal -> Ok (refusal_lines refusal) | Ok owned -> Ok (found_lines owned.found)
  with e -> Error (Printexc.to_string e)

(* A divergence the list names: its program, under the programs folder;
   the port's `kava-found 1` line after the heading, as it must be; and
   why the port departs from the Roc. *)
type divergence = { program : string; outcome : string; reason : string }

(* The divergences list: blocks of `program`, `expect` and `why` lines,
   each key and its value split by the first tab; `#` lines and blank
   lines are comments. Anything else stops the compare. *)
let divergences path =
  let fail why = Printf.printf "found: %s: %s\n" path why; exit 2 in
  let field line =
    match String.index_opt line '\t' with
    | Some at -> (String.sub line 0 at, String.sub line (at + 1) (String.length line - at - 1))
    | None -> fail ("a line with no tab: " ^ line)
  in
  let rec blocks listed lines =
    match lines with
    | [] -> List.rev listed
    | line :: rest when line = "" || line.[0] = '#' -> blocks listed rest
    | a :: b :: c :: rest -> (
      match (field a, field b, field c) with
      | ("program", program), ("expect", outcome), ("why", reason) when reason <> "" -> blocks ({ program; outcome; reason } :: listed) rest
      | _ -> fail ("a block is not `program`, `expect` and `why`, each given: " ^ a))
    | line :: _ -> fail ("a block cut short: " ^ line)
  in
  blocks [] (String.split_on_char '\n' (read path))

(* The step a refusal oracle names, if it is one. *)
let oracle_step oracle =
  match String.split_on_char '\n' oracle with
  | _ :: refusal :: _ -> (match String.split_on_char '\t' refusal with "refused" :: step :: _ -> Some step | _ -> None)
  | _ -> None

let () =
  match Sys.argv with
  | [| _; folder; steps; listed_path |] ->
    let order = String.split_on_char ',' steps in
    (match List.filter (fun s -> rank order s = None) ported_steps with
     | [] -> ()
     | missing ->
       Printf.printf "found: the port runs %s, which the steps given (%s) don't name\n" (String.concat ", " missing) steps;
       exit 2);
    let later_steps = List.filter (fun s -> not (List.mem s ported_steps)) order in
    let all = programs folder in
    let listed =
      List.filter
        (fun entry -> match String.split_on_char '\t' entry.outcome with "refused" :: step :: _ -> rank order step <> None | _ -> true)
        (divergences listed_path)
    in
    let listed_by_path = Hashtbl.create 16 in
    List.iter
      (fun entry ->
        let path = Filename.concat folder entry.program in
        if Hashtbl.mem listed_by_path path then (Printf.printf "found: %s lists %s twice\n" listed_path entry.program; exit 2);
        Hashtbl.replace listed_by_path path entry)
      listed;
    let found_matched = ref 0 and refusals_matched = ref 0 and listed_matched = ref 0 and later_layer = ref 0 and differing = ref [] in
    List.iter
      (fun entry -> if not (List.mem (Filename.concat folder entry.program) all) then differing := (entry.program, "listed as a divergence, but no such program") :: !differing)
      listed;
    List.iter
      (fun path ->
        let oracle = read (path ^ ".found") in
        let step = oracle_step oracle in
        match (port_found_lines ~file:(Filename.basename path) (read path), Hashtbl.find_opt listed_by_path path) with
        | Error why, _ -> differing := (path, "the run broke: " ^ why) :: !differing
        | Ok got, Some entry ->
          let expected = "kava-found 1\n" ^ entry.outcome ^ "\n" in
          if got = oracle then differing := (path, "listed as a divergence, but the port matches the oracle again: drop its entry") :: !differing
          else if got = expected then incr listed_matched
          else
            differing :=
              (path, Printf.sprintf "listed as a divergence (%s):\n    listed: %s\n    port:   %s" entry.reason entry.outcome (List.nth (String.split_on_char '\n' got) 1))
              :: !differing
        | Ok got, None when (match step with Some s -> List.mem s later_steps | None -> false) -> (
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
        | Ok got, None when got = oracle -> if step = None then incr found_matched else incr refusals_matched
        | Ok got, None -> (
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) ->
            differing := (path, Printf.sprintf "line %d:\n    oracle: %s\n    port:   %s" line expected actual) :: !differing
          | None -> differing := (path, "differs, but no line does (a line break)") :: !differing))
      all;
    let differing = List.rev !differing in
    (* Every step ported, no oracle can be a later layer's, and the line
       says so plainly. *)
    let later_said = if later_steps = [] then "" else " (U4's steps), not compared" in
    Printf.printf "found: %d of %d match (%d Founds, %d refusals); %d differ as listed (%s); %d refused by a later layer%s; %d differ\n"
      (!found_matched + !refusals_matched) (List.length all) !found_matched !refusals_matched !listed_matched listed_path !later_layer later_said
      (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated> <oracles/middle/divergences.txt>\n" Sys.argv.(0);
    exit 2
