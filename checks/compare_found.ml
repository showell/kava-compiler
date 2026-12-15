(* Hand-written, not generated. The middle's compare for its unit U3, the
   ownership rules (docs/MIDDLE.md): every program under
   oracles/middle/programs, read by the hand middle's steps of
   KavaProgram.read up to the ownership rules' found (Middle.Kava_program,
   the one home of their order), printed in the `kava-found 1` format
   (docs/MIDDLE.md, section 3), and compared byte for byte with its
   `<program>.found` oracle.

     compare_found.exe <oracles/middle/programs> <steps>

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
   - differs: anything else, each named with its first differing line; a
     later-layer oracle the port refuses at a step before the oracle's
     (kava passed that step) differs too, named with both steps.

   It prints the counts and the first differences, and exits 1 when any
   program differs.

   Then the handover census, over every program the port finds (no
   oracle prints these, so it holds them to what the reader and the oracle
   do say): U3's proved holds and owned handovers (Ownership_facts' held
   and handovers, which W8's escapes read). Per program,
   - the holds are the reader's: one row for each `own let` or `own const`
     and for each named parameter written `own`, `lent` or `inout`;
   - each handover is of a variable with an Owned or Owned_const row;
   - each move `kava-found 1` prints (oracle-held) is some handover's place.
   A program breaking one differs, named. The line counts the handovers by
   where they go, so a drop in one kind shows:
   `handovers: H in P programs (r returned, t thrown, b bound, u unpacked,
   s stored, o own arguments, c captured); holds K (owned, owned const,
   inout, lent); moves M of M at a handover; D differ`. *)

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

(* The handover census's running counts (the header's last part). *)
type census = {
  mutable programs : int;
  into_counts : int array;  (* by [into_index] *)
  hold_counts : int array;  (* by [hold_index] *)
  mutable moves : int;
  mutable moves_at_handover : int;
  mutable census_differ : (string * string) list;
}

let into_names = [| "returned"; "thrown"; "bound"; "unpacked"; "stored"; "own arguments"; "captured" |]
let hold_names = [| "owned"; "owned const"; "inout"; "lent" |]

let into_index (into : Middle.Ownership_facts.into) =
  match into with Returned -> 0 | Thrown -> 1 | Bound _ -> 2 | Unpacked -> 3 | Stored -> 4 | Own_argument _ -> 5 | Captured -> 6

let hold_index (mode : Middle.Ownership_facts.held_mode) = match mode with Owned -> 0 | Owned_const -> 1 | In_out -> 2 | Lent -> 3

let census = {
  programs = 0; into_counts = Array.make (Array.length into_names) 0; hold_counts = Array.make (Array.length hold_names) 0;
  moves = 0; moves_at_handover = 0; census_differ = [] }

(* One found program's holds and handovers counted and held to the
   header's three rules. *)
let census_taken path (owned : Middle.Kava_program.owned) =
  let found = owned.found and reader = owned.reader in
  census.programs <- census.programs + 1;
  let differ why = census.census_differ <- (path, why) :: census.census_differ in
  List.iter (fun (h : Middle.Ownership_facts.held) -> census.hold_counts.(hold_index h.mode) <- census.hold_counts.(hold_index h.mode) + 1) found.held;
  List.iter (fun (h : Middle.Ownership_facts.handover) -> census.into_counts.(into_index h.into) <- census.into_counts.(into_index h.into) + 1) found.handovers;
  let written_holds =
    List.length reader.owned_declared
    + List.fold_left
        (fun n (held : Middle.Reader_facts.parameter_holds) ->
          n + List.length (List.filter (fun (p : Middle.Reader_facts.parameter_hold) -> p.hold <> Shared && p.parameter <> Patterned) held.holds))
        0 reader.parameter_holds
  in
  if written_holds <> List.length found.held then
    differ (Printf.sprintf "%d holds proved, and the reader read %d `own` declarations and held named parameters" (List.length found.held) written_holds);
  let owned_ids = Hashtbl.create 16 in
  List.iter
    (fun (h : Middle.Ownership_facts.held) -> match h.mode with Owned | Owned_const -> Hashtbl.replace owned_ids (Binding.to_int h.binding) () | In_out | Lent -> ())
    found.held;
  List.iter
    (fun (h : Middle.Ownership_facts.handover) ->
      if not (Hashtbl.mem owned_ids (Binding.to_int h.binding)) then
        differ (Printf.sprintf "`%s` is handed over at %d:%d, and no owned hold of it was proved" h.name h.at.line h.at.column))
    found.handovers;
  let places = Hashtbl.create 16 in
  List.iter (fun (h : Middle.Ownership_facts.handover) -> Hashtbl.replace places h.at.offset ()) found.handovers;
  List.iter
    (fun (p : Lexer.source_position) ->
      census.moves <- census.moves + 1;
      if Hashtbl.mem places p.offset then census.moves_at_handover <- census.moves_at_handover + 1
      else differ (Printf.sprintf "the move at %d:%d is no handover's place" p.line p.column))
    found.moves

(* The hand middle's `kava-found 1` lines of [text], as FoundLines.roc's
   found_of runs its steps, U4's left out, a Found taken into the census;
   or how the run broke. *)
let port_found_lines ~path ~file text : (string, string) result =
  try
    match Middle.Kava_program.owned ~file text with
    | Error refusal -> Ok (refusal_lines refusal)
    | Ok owned ->
      census_taken path owned;
      Ok (found_lines owned.found)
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
        match port_found_lines ~path ~file:(Filename.basename path) (read path) with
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
    (* Every step ported, no oracle can be a later layer's, and the line
       says so plainly. *)
    let later_said = if later_steps = [] then "" else " (U4's steps), not compared" in
    Printf.printf "found: %d of %d match (%d Founds, %d refusals); %d refused by a later layer%s; %d differ\n"
      (!found_matched + !refusals_matched) (List.length all) !found_matched !refusals_matched !later_layer later_said
      (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    let census_differ = List.rev census.census_differ in
    let counted names counts = String.concat ", " (Array.to_list (Array.mapi (fun i name -> Printf.sprintf "%d %s" counts.(i) name) names)) in
    Printf.printf "handovers: %d in %d programs (%s); holds %d (%s); moves %d of %d at a handover; %d differ\n"
      (Array.fold_left ( + ) 0 census.into_counts) census.programs (counted into_names census.into_counts)
      (Array.fold_left ( + ) 0 census.hold_counts) (counted hold_names census.hold_counts)
      census.moves_at_handover census.moves (List.length census_differ);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) census_differ;
    if differing <> [] || census_differ <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated>\n" Sys.argv.(0);
    exit 2
