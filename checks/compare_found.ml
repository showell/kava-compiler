let read path = In_channel.with_open_bin path In_channel.input_all

let programs folder = Corpus.programs folder ~marker:".proved"

let ported_steps = [ "tokens"; "reader"; "claims"; "ghosts"; "tree"; "expects"; "defaults"; "math"; "searches"; "builtins"; "found" ]

let rank order step =
  let rec go i = function [] -> None | s :: rest -> if s = step then Some i else go (i + 1) rest in
  go 0 order

type census = {
  mutable programs : int;
  into_counts : int array;
  hold_counts : int array;
  mutable spends : int;
  mutable census_differ : (string * string) list;
}

let into_names = [| "returned"; "thrown"; "bound"; "unpacked"; "stored"; "own arguments"; "printed"; "captured" |]
let hold_names = [| "owned"; "owned const"; "inout"; "lent" |]

let into_index (into : Middle.Ownership_facts.into) =
  match into with Returned -> 0 | Thrown -> 1 | Bound _ -> 2 | Unpacked -> 3 | Stored -> 4 | Own_argument _ -> 5 | Printed -> 6 | Captured -> 7

let hold_index (mode : Middle.Ownership_facts.held_mode) = match mode with Owned -> 0 | Owned_const -> 1 | In_out -> 2 | Lent -> 3

let census = {
  programs = 0; into_counts = Array.make (Array.length into_names) 0; hold_counts = Array.make (Array.length hold_names) 0;
  spends = 0; census_differ = [] }

let census_taken path (owned : Middle.Kava_program.owned) =
  let found = owned.found and reader = owned.reader in
  census.programs <- census.programs + 1;
  let differ why = census.census_differ <- (path, why) :: census.census_differ in
  List.iter (fun (h : Middle.Ownership_facts.held) -> census.hold_counts.(hold_index h.mode) <- census.hold_counts.(hold_index h.mode) + 1) found.held;
  List.iter (fun (h : Middle.Ownership_facts.handover) -> census.into_counts.(into_index h.into) <- census.into_counts.(into_index h.into) + 1) found.handovers;
  match Middle.Ownership.found_with_spends reader owned.tree ~uses:owned.uses with
  | Error refusal -> differ ("the second walk refused it: " ^ refusal.why)
  | Ok (again, spends) ->
    if again <> found then differ "the second walk found other holds or handovers";
    census.spends <- census.spends + List.length (List.sort_uniq compare (Long_lists.map (fun (b, line) -> (Binding.to_int b, line)) spends));
    List.iter differ (Handover_census.differences ~reader ~tree:owned.tree.tree ~found ~spends)

let port_found_lines ~path ~file text : (string, string) result =
  try
    let owned = Middle.Kava_program.owned ~file text in
    (match owned with Ok owned -> census_taken path owned | Error _ -> ());
    Ok (Oracle_texts.found_of_owned owned)
  with e -> Error (Printexc.to_string e)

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
        match port_found_lines ~path ~file:(Filename.basename path) (Corpus.read_source path) with
        | Error why -> differing := (path, "the run broke: " ^ why) :: !differing
        | Ok got when (match step with Some s -> List.mem s later_steps | None -> false) -> (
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
    let later_said = if later_steps = [] then "" else " (U4's steps), not compared" in
    Printf.printf "found: %d of %d match (%d Founds, %d refusals); %d refused by a later layer%s; %d differ\n"
      (!found_matched + !refusals_matched) (List.length all) !found_matched !refusals_matched !later_layer later_said
      (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    let census_differ = List.rev census.census_differ in
    let counted names counts = String.concat ", " (Array.to_list (Array.mapi (fun i name -> Printf.sprintf "%d %s" counts.(i) name) names)) in
    Printf.printf "handovers: %d in %d programs (%s); holds %d (%s); %d owned spends, each a handover's; %d differ\n"
      (Array.fold_left ( + ) 0 census.into_counts) census.programs (counted into_names census.into_counts)
      (Array.fold_left ( + ) 0 census.hold_counts) (counted hold_names census.hold_counts)
      census.spends (List.length census_differ);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) census_differ;
    if differing <> [] || census_differ <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated>\n" Sys.argv.(0);
    exit 2
