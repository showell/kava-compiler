let read path = In_channel.with_open_bin path In_channel.input_all

let programs folder = Corpus.programs folder ~marker:".proved"

type outcome = Refused of string | Read of string

let functions_held = ref 0 and read_faults = ref []

let read_checked ~file (read : Middle.Kava_program.read) =
  let owned = read.typed.ruled.owned in
  let count = ref 0 in
  Middle.Tree_nodes.iter (fun node -> match node with An_expression (Function _) | A_statement (Function_declaration _) -> incr count | _ -> ()) (Ast.program_statements owned.tree.tree);
  if !count = owned.tree.function_count then incr functions_held
  else read_faults := (file, Printf.sprintf "Tree_nodes visits %d functions, the parser numbered %d" !count owned.tree.function_count) :: !read_faults

let port_outcome ~file text : (outcome, string) result =
  try
    let read = Middle.Kava_program.read ~file text in
    (match read with Ok read -> read_checked ~file read | Error _ -> ());
    match Oracle_texts.proved_of_read read with
    | Proved_refused line -> Ok (Refused line)
    | Proved_read lines -> Ok (Read lines)
  with e -> Error (Printexc.to_string e)

let oracle_outcome path oracle =
  let header = "kava-proved 1\n" in
  let after_header = if String.starts_with ~prefix:header oracle then String.sub oracle (String.length header) (String.length oracle - String.length header) else "" in
  match String.split_on_char '\n' oracle with
  | "kava-proved 1" :: second :: _ when String.starts_with ~prefix:"refused\t" second -> Refused second
  | "kava-proved 1" :: second :: _ when String.starts_with ~prefix:"traps\t" second -> Read after_header
  | _ ->
    Printf.printf "proved rules: %s is no `kava-proved 1` oracle: neither a refusal nor a `traps` line after its header\n" path;
    exit 2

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
  | [| _; folder |] | [| _; folder; "take" |] ->
    let take = Array.length Sys.argv = 3 in
    let outcomes = ref [] in
    let sorted path outcome = outcomes := (path, outcome) :: !outcomes in
    let all = programs folder in
    let reads = ref 0 and refusals = ref 0 and differing = ref [] in
    let differ path detail = differing := (path, detail) :: !differing in
    List.iter
      (fun path ->
        let oracle = oracle_outcome (path ^ ".proved") (read (path ^ ".proved")) in
        match port_outcome ~file:(Filename.basename path) (Corpus.read_source path) with
        | Error why -> differ path ("the run broke: " ^ why)
        | Ok got -> (
          match oracle with
          | _ when got = oracle -> ( match oracle with Read _ -> sorted path "reads"; incr reads | Refused _ -> sorted path "refused alike"; incr refusals)
          | _ -> differ path (Printf.sprintf "\n    oracle: %s\n    port:   %s" (said oracle ~other:got) (said got ~other:oracle))))
      all;
    let moved, written = Oracle_compare.outcomes_moved ~take ~held:(Filename.concat (Filename.dirname folder) "proved_outcomes.txt") !outcomes in
    List.iter (fun line -> differ line ("its outcome moved; this run's outcomes: " ^ written)) moved;
    let differing = List.rev !differing in
    Printf.printf "proved rules: %d of %d match (%d reads, %d refusals); %d differ\n" (!reads + !refusals) (List.length all) !reads !refusals (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    let read_faults = List.rev !read_faults in
    Printf.printf "compilers' trees: %d programs' functions all visited; %d differ\n" !functions_held (List.length read_faults);
    List.iteri (fun i (file, detail) -> if i < 10 then Printf.printf "  %s, %s\n" file detail) read_faults;
    if differing <> [] || read_faults <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> [take]\n" Sys.argv.(0);
    exit 2
