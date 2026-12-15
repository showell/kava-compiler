(* Hand-written, not generated. The middle's compare of the steps after
   the ownership rules, the type rules among them (the U4/U5 design's steps
   U4-4, U5-1 and U5-2), with the `kava-proved 1` oracles: every program
   under oracles/middle/programs, read by the hand middle's steps of
   KavaProgram.read_steps that it has (Middle.Kava_program.read), and held
   to its `<program>.proved` whole: its refusal line, or what typing
   proved, printed by Proved_lines.

     compare_proved.exe <oracles/middle/programs> <steps>

   <steps> is the format's steps in KavaProgram.read_steps' order, comma
   separated: found_format.shale's FOUND_STEPS, then proved_format.shale's
   READ_STEPS, their homes. The port runs every step but [later_steps]
   below, the contracts, which U7 writes. So, first, a run that breaks (an
   exception) differs, whatever the oracle says. Then every program falls in
   one kind, every one counted:

   - match, a read: the oracle reads the program, and the port's lines
     (judged, traps, declared fields, bindings, expressions, signatures)
     are the oracle's, byte for byte;
   - match, a refusal: the oracle refuses at a step the port has, and the
     port's refusal line is the oracle's, byte for byte;
   - later layer: the oracle refuses at the contracts, and the port passes
     every step before them (it may refuse at arity or expects-cut, the
     steps after them, which it can't yet order against them);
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

(* The port's outcome, or how its run broke. *)

let port_outcome ~file text : (outcome, string) result =
  let line (refusal : Middle.Refusal.t) =
    Refused (Printf.sprintf "refused\t%s\t%d\t%d\t%s" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column refusal.why)
  in
  try
    match Middle.Kava_program.read ~file text with
    | Error refusal -> Ok (line refusal)
    | Ok { typed; _ } -> let reader = typed.ruled.owned.reader in
      let declared_fields =
        if typed.ruled.is_judged then Long_lists.map (fun (field : Middle.Reader_facts.typed_field) -> (Middle.Tokens.get reader.tokens field.name_index).position) reader.typed_fields
        else []
      in
      Ok (Read (Proved_lines.lines ~is_judged:typed.ruled.is_judged ~declared_fields typed.proved))
  with e -> Error (Printexc.to_string e)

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

let () =
  match Sys.argv with
  | [| _; folder; steps |] ->
    let order = String.split_on_char ',' steps in
    (match List.filter (fun s -> rank order s = None) later_steps with
     | [] -> ()
     | missing ->
       Printf.printf "proved rules: the steps given (%s) don't name %s\n" steps (String.concat ", " missing);
       exit 2);
    let all = programs folder in
    let reads = ref 0 and refusals = ref 0 and later_layer = ref 0 and differing = ref [] in
    let differ path detail = differing := (path, detail) :: !differing in
    List.iter
      (fun path ->
        let oracle = oracle_outcome (path ^ ".proved") (read (path ^ ".proved")) in
        match port_outcome ~file:(Filename.basename path) (read path) with
        | Error why -> differ path ("the run broke: " ^ why)
        | Ok got -> (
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
    Printf.printf "proved rules: %d of %d match (%d reads, %d refusals); %d refused by a later layer (%s); %d differ\n"
      (!reads + !refusals) (List.length all) !reads !refusals !later_layer (String.concat ", " later_steps) (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated>\n" Sys.argv.(0);
    exit 2
