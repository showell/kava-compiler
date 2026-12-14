(* Hand-written, not generated. The middle's compare of U4's rules after
   the ownership rules (the U4/U5 design's step U4-4) with the `kava-proved
   1` oracles, refusals only: every program under oracles/middle/programs,
   read by the hand middle's steps of KavaProgram.read_steps that it has
   (Middle.Kava_program.ruled, then its arity step), and held to the
   refusal line of its `<program>.proved`, or to its being read.

     compare_proved.exe <oracles/middle/programs> <steps> <oracles/middle/divergences.txt>

   <steps> is the format's steps in KavaProgram.read_steps' order, comma
   separated: found_format.shale's FOUND_STEPS, then proved_format.shale's
   READ_STEPS, their homes. The port runs every step but [later_steps]
   below, the type rules and the contracts, which U5 and U7 write. So,
   first, a run that breaks (an exception) differs, whatever the oracle
   says. Then every program falls in one kind, every one counted:

   - match, a read: the oracle reads the program, and the port refuses it
     at no step it has (its tables are U5's, not compared here);
   - match, a refusal: the oracle refuses at a step the port has, and the
     port's refusal line is the oracle's, byte for byte;
   - differs as listed: a program the divergences list names (the same list
     the found compare reads; its `expect` line is a refusal line of this
     format too): the port's refusal line is the listed one. A listed
     program whose port matches the oracle again, or gives anything else,
     differs; so does an entry naming no program;
   - later layer: the oracle refuses at the type rules or the contracts,
     and the port passes every step before them (it may refuse at arity,
     the step after them, which it can't yet order against them);
   - differs: anything else, each named with both lines.

   It prints the counts and the first differences, and exits 1 when any
   program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* The steps of the format the port doesn't run yet. *)
let later_steps = [ "typing"; "contracts" ]

let rank order step =
  let rec go i = function [] -> None | s :: rest -> if s = step then Some i else go (i + 1) rest in
  go 0 order

(* The port's answer: the refusal line it prints, or None for a program it
   reads through every step it has. *)
let port_refusal ~file text : (string option, string) result =
  let line (refusal : Middle.Refusal.t) =
    Some (Printf.sprintf "refused\t%s\t%d\t%d\t%s" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column refusal.why)
  in
  try
    match Middle.Kava_program.ruled ~file text with
    | Error refusal -> Ok (line refusal)
    | Ok ruled -> ( match Middle.Kava_program.arity_reported ruled with Error refusal -> Ok (line refusal) | Ok () -> Ok None)
  with e -> Error (Printexc.to_string e)

(* The oracle's refusal line, or None for a program read. *)
let oracle_refusal oracle =
  match String.split_on_char '\n' oracle with
  | "kava-proved 1" :: second :: _ when String.starts_with ~prefix:"refused\t" second -> Some second
  | _ -> None

let step_word line = match String.split_on_char '\t' line with "refused" :: step :: _ -> step | _ -> ""

type divergence = { program : string; outcome : string; reason : string }

(* The divergences list, as compare_found reads it. *)
let divergences path =
  let fail why = Printf.printf "proved rules: %s: %s\n" path why; exit 2 in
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

let () =
  match Sys.argv with
  | [| _; folder; steps; listed_path |] ->
    let order = String.split_on_char ',' steps in
    (match List.filter (fun s -> rank order s = None) later_steps with
     | [] -> ()
     | missing ->
       Printf.printf "proved rules: the steps given (%s) don't name %s\n" steps (String.concat ", " missing);
       exit 2);
    let all = programs folder in
    let listed_by_path = Hashtbl.create 16 in
    let listed = divergences listed_path in
    List.iter
      (fun entry ->
        let path = Filename.concat folder entry.program in
        if Hashtbl.mem listed_by_path path then (Printf.printf "proved rules: %s lists %s twice\n" listed_path entry.program; exit 2);
        Hashtbl.replace listed_by_path path entry)
      listed;
    let reads = ref 0 and refusals = ref 0 and listed_matched = ref 0 and later_layer = ref 0 and differing = ref [] in
    let differ path detail = differing := (path, detail) :: !differing in
    List.iter (fun entry -> if not (List.mem (Filename.concat folder entry.program) all) then differ entry.program "listed as a divergence, but no such program") listed;
    let said line = match line with Some line -> line | None -> "read" in
    List.iter
      (fun path ->
        let oracle = oracle_refusal (read (path ^ ".proved")) in
        match (port_refusal ~file:(Filename.basename path) (read path), Hashtbl.find_opt listed_by_path path) with
        | Error why, _ -> differ path ("the run broke: " ^ why)
        | Ok got, Some entry ->
          if got = oracle then differ path "listed as a divergence, but the port matches the oracle again: drop its entry"
          else if got = Some entry.outcome then incr listed_matched
          else differ path (Printf.sprintf "listed as a divergence (%s):\n    listed: %s\n    port:   %s" entry.reason entry.outcome (said got))
        | Ok got, None -> (
          match oracle with
          | Some line when List.mem (step_word line) later_steps -> (
            (* kava passed every step before the oracle's, so the port may
               refuse only at a step after it. *)
            match got with
            | Some port_line when rank order (step_word port_line) < rank order (step_word line) ->
              differ path (Printf.sprintf "the port refuses before the oracle's %s, which kava reached:\n    port:   %s" (step_word line) port_line)
            | _ -> incr later_layer)
          | _ when got = oracle -> if oracle = None then incr reads else incr refusals
          | _ -> differ path (Printf.sprintf "\n    oracle: %s\n    port:   %s" (said oracle) (said got))))
      all;
    let differing = List.rev !differing in
    Printf.printf "proved rules: %d of %d match (%d reads, %d refusals); %d differ as listed (%s); %d refused by a later layer (%s); %d differ\n"
      (!reads + !refusals) (List.length all) !reads !refusals !listed_matched listed_path !later_layer (String.concat ", " later_steps) (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated> <oracles/middle/divergences.txt>\n" Sys.argv.(0);
    exit 2
