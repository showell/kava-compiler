(* Hand-written, not generated. The middle's compare of the steps after
   the ownership rules, the type rules among them (the U4/U5 design's steps
   U4-4, U5-1 and U5-2), with the `kava-proved 1` oracles: every program
   under oracles/middle/programs, read by the hand middle's steps of
   KavaProgram.read_steps that it has (Middle.Kava_program.typed), and held
   to its `<program>.proved` whole: its refusal line, or what typing
   proved, printed by Proved_lines.

     compare_proved.exe <oracles/middle/programs> <steps> <oracles/middle/divergences.txt>

   <steps> is the format's steps in KavaProgram.read_steps' order, comma
   separated: found_format.shale's FOUND_STEPS, then proved_format.shale's
   READ_STEPS, their homes. The port runs every step but [later_steps]
   below, the contracts, which U7 writes. So, first, a run that breaks (an
   exception) differs, whatever the oracle says. Then every program falls in
   one kind, every one counted:

   - match, a read: the oracle reads the program, and the port's lines
     (judged, traps, declared fields, bindings, expressions, signatures)
     are the oracle's, byte for byte;
   - awaits the walk: the type rules' walk met a form U5-2 hasn't ported
     (Typing.Walk_awaited), counted apart and never a match; the forms
     met most are printed;
   - match, a refusal: the oracle refuses at a step the port has, and the
     port's refusal line is the oracle's, byte for byte;
   - differs as listed: a program the divergences list names (the same list
     the found compare reads; its `expect` line is a refusal line of this
     format too): the port's refusal line is the listed one. A listed
     program whose port matches the oracle again, or gives anything else,
     differs; so does an entry naming no program;
   - later layer: the oracle refuses at the contracts, and the port passes
     every step before them (it may refuse at arity, the step after them,
     which it can't yet order against them);
   - differs: anything else, each named with both lines.

   An oracle that is neither a refusal nor a read, as the format writes
   them, stops the compare. It prints the counts and the first
   differences, and exits 1 when any program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* The steps of the format the port doesn't run yet. *)
let later_steps = [ "contracts" ]

let rank order step =
  let rec go i = function [] -> None | s :: rest -> if s = step then Some i else go (i + 1) rest in
  go 0 order

(* A program's outcome as this compare reads it: refused, by its refusal
   line, or read, by its lines after the header. *)
type outcome = Refused of string | Read of string

(* The port's outcome, or the form its walk awaits, or how its run broke. *)
type port = Outcome of outcome | Awaiting of string

let port_outcome ~file text : (port, string) result =
  let line (refusal : Middle.Refusal.t) =
    Refused (Printf.sprintf "refused\t%s\t%d\t%d\t%s" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column refusal.why)
  in
  try
    match Middle.Kava_program.typed ~file text with
    | Error refusal -> Ok (Outcome (line refusal))
    | Ok typed -> let reader = typed.ruled.owned.reader in
      let declared_fields =
        if typed.ruled.is_judged then Long_lists.map (fun (field : Middle.Reader_facts.typed_field) -> (Middle.Tokens.get reader.tokens field.name_index).position) reader.typed_fields
        else []
      in
      Ok (Outcome (Read (Proved_lines.lines ~is_judged:typed.ruled.is_judged ~declared_fields typed.proved)))
  with
  | Middle.Typing.Walk_awaited form -> Ok (Awaiting form)
  | e -> Error (Printexc.to_string e)

(* The oracle's outcome, by its header and second line; anything else
   stops the compare. *)
let oracle_outcome path oracle =
  let header = "kava-proved 1\n" in
  let after_header = if String.starts_with ~prefix:header oracle then String.sub oracle (String.length header) (String.length oracle - String.length header) else "" in
  match String.split_on_char '\n' oracle with
  | "kava-proved 1" :: second :: _ when String.starts_with ~prefix:"refused\t" second -> Refused second
  | "kava-proved 1" :: ("judged\ttrue" | "judged\tfalse") :: _ -> Read after_header
  | _ ->
    Printf.printf "proved rules: %s is no `kava-proved 1` oracle: neither a refusal nor a `judged` line after its header\n" path;
    exit 2

let step_word line = match String.split_on_char '\t' line with "refused" :: step :: _ -> step | _ -> ""

(* An outcome as a difference names it: a refusal's line, or a read's
   first line that differs from the other's. *)
let said (outcome : outcome) ~(other : outcome) =
  match (outcome, other) with
  | Refused line, _ -> line
  | Read text, Refused _ -> "read: " ^ List.hd (String.split_on_char '\n' text)
  | Read text, Read theirs ->
    let rec first_apart mine theirs =
      match (mine, theirs) with
      | line :: rest, other :: others -> if line = other then first_apart rest others else "read: " ^ line
      | line :: _, [] -> "read: " ^ line
      | [], _ -> "read: (no more lines)"
    in
    first_apart (String.split_on_char '\n' text) (String.split_on_char '\n' theirs)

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
    let awaiting = Hashtbl.create 16 in
    let differ path detail = differing := (path, detail) :: !differing in
    List.iter (fun entry -> if not (List.mem (Filename.concat folder entry.program) all) then differ entry.program "listed as a divergence, but no such program") listed;
    List.iter
      (fun path ->
        let oracle = oracle_outcome (path ^ ".proved") (read (path ^ ".proved")) in
        match (port_outcome ~file:(Filename.basename path) (read path), Hashtbl.find_opt listed_by_path path) with
        | Error why, _ -> differ path ("the run broke: " ^ why)
        | Ok (Awaiting form), _ -> Hashtbl.replace awaiting form (path :: Option.value (Hashtbl.find_opt awaiting form) ~default:[])
        | Ok (Outcome got), Some entry ->
          if got = oracle then differ path "listed as a divergence, but the port matches the oracle again: drop its entry"
          else if got = Refused entry.outcome then incr listed_matched
          else differ path (Printf.sprintf "listed as a divergence (%s):\n    listed: %s\n    port:   %s" entry.reason entry.outcome (said got ~other:oracle))
        | Ok (Outcome got), None -> (
          match oracle with
          | Refused line when List.mem (step_word line) later_steps -> (
            (* kava passed every step before the oracle's, so the port may
               refuse only at a step after it. *)
            match got with
            | Refused port_line when rank order (step_word port_line) < rank order (step_word line) ->
              differ path (Printf.sprintf "the port refuses before the oracle's %s, which kava reached:\n    port:   %s" (step_word line) port_line)
            | Refused _ | Read _ -> incr later_layer)
          | _ when got = oracle -> ( match oracle with Read _ -> incr reads | Refused _ -> incr refusals)
          | _ -> differ path (Printf.sprintf "\n    oracle: %s\n    port:   %s" (said oracle ~other:got) (said got ~other:oracle))))
      all;
    let differing = List.rev !differing in
    let awaiting_count = Hashtbl.fold (fun _ paths count -> count + List.length paths) awaiting 0 in
    Printf.printf "proved rules: %d of %d match (%d reads, %d refusals); %d differ as listed (%s); %d await the typing walk; %d refused by a later layer (%s); %d differ\n"
      (!reads + !refusals) (List.length all) !reads !refusals !listed_matched listed_path awaiting_count !later_layer (String.concat ", " later_steps)
      (List.length differing);
    let forms = List.sort (fun (_, one) (_, other) -> compare (List.length other) (List.length one)) (List.of_seq (Hashtbl.to_seq awaiting)) in
    List.iteri (fun i (form, paths) -> if i < 12 then Printf.printf "  awaits %s: %d (%s)\n" form (List.length paths) (List.hd paths)) forms;
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated> <oracles/middle/divergences.txt>\n" Sys.argv.(0);
    exit 2
