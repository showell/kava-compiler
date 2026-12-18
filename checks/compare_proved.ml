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
     every step before them (it may refuse at arity, the step after them,
     which it can't yet order against them);
   - beyond the Roc: the oracle reads it, and the port refuses it by a rule
     of kava's own the Roc lacks, as checks/beyond_roc.ml lists it;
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

(* The corpus's checks of what `read` adds, each a count, no oracle:
   - each program with expects: C3's top-level statements start where the
     reparse with the expects cut (Ownership.parse_blanked, Expects_cut)
     starts its own, so C3 is the program less exactly its expects;
   - each program read: the functions Tree_nodes visits number the
     parser's function count, as C3's `captures` reads them. *)
let with_expects = ref 0 and functions_held = ref 0 and read_faults = ref []

(* The starts of the rules' statements C3 kept: a subsequence, by
   physical equality, in one pass. *)
let kept_starts (resolved : Resolve.resolved_program) (kept : Ast.statement list) =
  let rec go starts statements kept found =
    match (starts, statements, kept) with
    | start :: starts, statement :: statements, next :: kept_left when statement == next -> go starts statements kept_left (start :: found)
    | _ :: starts, _ :: statements, kept -> go starts statements kept found
    | _ -> List.rev found
  in
  go resolved.statement_starts resolved.tree.statements kept []

let read_checked ~file (read : Middle.Kava_program.read) =
  let owned = read.typed.ruled.owned in
  let count = ref 0 in
  Middle.Tree_nodes.iter (fun node -> match node with An_expression (Function _) | A_statement (Function_declaration _) -> incr count | _ -> ()) owned.tree.tree.statements;
  if !count = owned.tree.function_count then incr functions_held
  else read_faults := (file, Printf.sprintf "Tree_nodes visits %d functions, the parser numbered %d" !count owned.tree.function_count) :: !read_faults;
  if owned.reader.expects <> [] then
    match Middle.Ownership.parse_blanked owned.reader Expects_cut with
    | Error (refusal : Middle.Refusal.t) -> read_faults := (file, "the reparse with the expects cut refuses: " ^ refusal.why) :: !read_faults
    | Ok cut ->
      if kept_starts owned.tree read.compilers_tree.statements = cut.statement_starts && List.length read.compilers_tree.statements = List.length cut.tree.statements then incr with_expects
      else read_faults := (file, "C3's statements are not the reparse's") :: !read_faults

(* The port's outcome, or how its run broke. *)

let port_outcome ~file text : (outcome, string) result =
  try
    let read = Middle.Kava_program.read ~file text in
    (match read with Ok read -> read_checked ~file read | Error _ -> ());
    match Oracle_texts.proved_of_read read with
    | Proved_refused line -> Ok (Refused line)
    | Proved_read lines -> Ok (Read lines)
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

(* A refusal line's text, its fifth field. *)
let refusal_why line = match String.split_on_char '\t' line with "refused" :: _ :: _ :: _ :: why :: _ -> why | _ -> ""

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
  | [| _; folder; steps |] | [| _; folder; steps; "take" |] ->
    let take = Array.length Sys.argv = 4 in
    let outcomes = ref [] in
    let sorted path outcome = outcomes := (path, outcome) :: !outcomes in
    let order = String.split_on_char ',' steps in
    (match List.filter (fun s -> rank order s = None) later_steps with
     | [] -> ()
     | missing ->
       Printf.printf "proved rules: the steps given (%s) don't name %s\n" steps (String.concat ", " missing);
       exit 2);
    let all = programs folder in
    let reads = ref 0 and refusals = ref 0 and later_layer = ref 0 and beyond = ref 0 and differing = ref [] in
    let differ path detail = differing := (path, detail) :: !differing in
    List.iter
      (fun path ->
        let oracle = oracle_outcome (path ^ ".proved") (Beyond_roc.as_held ~path (read (path ^ ".proved"))) in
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
            | Refused _ | Read _ -> sorted path "a later layer's"; incr later_layer)
          | _ when got = oracle -> ( match oracle with Read _ -> sorted path "reads"; incr reads | Refused _ -> sorted path "refused alike"; incr refusals)
          | Read _ when (match got with Refused line -> Beyond_roc.is_beyond ~path ~step:(step_word line) ~why:(refusal_why line) | Read _ -> false) -> sorted path "refused beyond the Roc"; incr beyond
          | _ -> differ path (Printf.sprintf "\n    oracle: %s\n    port:   %s" (said oracle ~other:got) (said got ~other:oracle))))
      all;
    (* Each program's outcome, held in oracles/middle/proved_outcomes.txt. *)
    let moved, written = Oracle_compare.outcomes_moved ~take ~held:(Filename.concat (Filename.dirname folder) "proved_outcomes.txt") !outcomes in
    List.iter (fun line -> differ line ("its outcome moved; this run's outcomes: " ^ written)) moved;
    let differing = List.rev !differing in
    Printf.printf "proved rules: %d of %d match (%d reads, %d refusals); %d refused by a later layer (%s); %d refused beyond the Roc (Beyond_roc); %d differ\n"
      (!reads + !refusals) (List.length all) !reads !refusals !later_layer (String.concat ", " later_steps) !beyond (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    let read_faults = List.rev !read_faults in
    Printf.printf "compilers' trees: %d programs with expects, each C3 the reparse's statements by start; %d programs' functions all visited; %d differ\n"
      !with_expects !functions_held (List.length read_faults);
    List.iteri (fun i (file, detail) -> if i < 10 then Printf.printf "  %s, %s\n" file detail) read_faults;
    if differing <> [] || read_faults <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <steps, comma separated> [take]\n" Sys.argv.(0);
    exit 2
