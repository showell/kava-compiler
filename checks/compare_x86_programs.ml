let census_differences ~file text (x86 : X86_lowering.Program_executable.executable) : bool * string list =
  let differences = ref [] in
  let differ s = differences := s :: !differences in
  let key = Lowering_facts.Trap_outcomes.key in
  let named (trap : Middle.Trap.t) = Printf.sprintf "the trap at line %d, column %d" trap.position.line trap.position.column in
  let outcome_text (o : Lowering_facts.Trap_outcomes.outcome option) =
    match o with Some Checked -> "Checked" | Some Kept -> "Kept" | Some Elided -> "Elided" | None -> "no outcome"
  in
  let compared =
  (match Wasm_lowering.Program_module.compiled ~file ~exports:[] ~keep:[] ~free_body:Listing text with
   | Compiled w ->
       let wasm = Hashtbl.create 64 in
       List.iter (fun ((trap : Middle.Trap.t), o) -> Hashtbl.replace wasm (key trap) o) w.census.trap_outcomes;
       if List.length w.census.trap_outcomes <> List.length x86.census.trap_outcomes then
         differ (Printf.sprintf "%d traps in wasm's census, %d in x86's" (List.length w.census.trap_outcomes) (List.length x86.census.trap_outcomes));
       List.iter
         (fun ((trap : Middle.Trap.t), o) ->
           match Hashtbl.find_opt wasm (key trap) with
           | Some w when w = o -> ()
           | Some w -> differ (Printf.sprintf "%s: x86 %s, wasm %s" (named trap) (outcome_text o) (outcome_text w))
           | None -> differ (Printf.sprintf "%s: in x86's census, not wasm's" (named trap)))
         x86.census.trap_outcomes;
       true
   | Kava_refused why -> differ ("wasm's build: kava refused it: " ^ why); true
   | Lowering_refused _ -> false)
  in
  let branches = Hashtbl.create 64 in
  List.iter (fun trap -> Hashtbl.replace branches (key trap) (1 + Option.value ~default:0 (Hashtbl.find_opt branches (key trap)))) x86.stub_branches;
  List.iter
    (fun ((trap : Middle.Trap.t), (o : Lowering_facts.Trap_outcomes.outcome option)) ->
      let n = Option.value ~default:0 (Hashtbl.find_opt branches (key trap)) in
      let is_unplaced : bool = List.exists (fun t -> key t = key trap) x86.unplaced_traps in
      match o with
      | Some Checked when n = 0 && not is_unplaced -> differ (Printf.sprintf "%s: Checked, with no branch to its stub" (named trap))
      | Some (Kept | Elided) when n > 0 -> differ (Printf.sprintf "%s: %s, with %d branches to a stub" (named trap) (outcome_text o) n)
      | None -> differ (Printf.sprintf "%s: no outcome" (named trap))
      | _ -> ())
    x86.census.trap_outcomes;
  List.iter
    (fun (w : X86_lowering.Program_executable.check_write) ->
      if w.branches <> w.writes then
        differ (Printf.sprintf "%s: a check written with %d branches to its stub, %d reaching it" (named w.trap) w.writes w.branches))
    x86.check_writes;
  (compared, List.rev !differences)

let check_heap_cap = 0x4000_0000L

let stated_heap_cap text : (int64 option, string) result =
  let marked = List.filter (fun line -> String.starts_with ~prefix:"// x86 check heap" line) (String.split_on_char '\n' text) in
  let parsed line = try Some (Scanf.sscanf line "// x86 check heap: %d MB%!" (fun mb -> mb)) with Scanf.Scan_failure _ | Failure _ | End_of_file -> None in
  match marked with
  | [] -> Ok None
  | [ line ] -> (
      match parsed line with
      | Some mb when mb > 0 -> Ok (Some (Int64.mul (Int64.of_int mb) 0x10_0000L))
      | _ -> Error (Printf.sprintf "its line %S is no `// x86 check heap: <n> MB`" line))
  | _ -> Error "it states its check heap twice"

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let races = Program_arguments.races oracles in
      let runs = Corpus.files_under ~suffix:".wasm-run" (Filename.concat oracles "programs") in
      let rows = Buffer.create 256 in
      let refused = ref 0 and differ = ref 0 and n = ref 0 and census_compared = ref 0 and census_differ = ref 0 in
      let verdicts = ref [] in
      List.iter
        (fun oracle ->
          incr n;
          let program = Filename.chop_suffix oracle ".wasm-run" in
          let text = Corpus.read_source program in
          match X86_lowering.Program_executable.compiled ~heap_cap:check_heap_cap ~poison:true ~file:(Filename.basename program) text with
          | exception Failure why -> incr differ; Printf.printf "DIFFER %s: %s\n" program why
          | exception Invalid_argument why -> incr differ; Printf.printf "DIFFER %s: kava bug: %s\n" program why
          | Kava_refused why -> incr differ; Printf.printf "DIFFER %s: kava refused it: %s\n" program why
          | Lowering_refused refusal ->
              incr refused;
              let place = match refusal.position with Some p -> Printf.sprintf "%d:%d" p.line p.column | None -> "-" in
              verdicts :=
                Printf.sprintf "%s\trefused\t%s\t%s\t%s\n" (Corpus.key program) (X86_lowering.Refusals.layer_word refusal.layer) place refusal.what
                :: !verdicts
          | Compiled ({ bytes; _ } as x86) ->
              verdicts := (Corpus.key program ^ "\tcompiled\n") :: !verdicts;
              let compared, found = census_differences ~file:(Filename.basename program) text x86 in
              if compared then incr census_compared;
              (match found with
               | [] -> ()
               | found -> incr census_differ; List.iter (fun d -> Printf.printf "CENSUS DIFFERS %s: %s\n" program d) found);
              match Program_arguments.of_program ~races program with
              | Json _ ->
                  incr differ;
                  Printf.printf "DIFFER %s: compiled, but its arguments are a JSON list, not passed yet\n" program
              | Words words ->
                  let file = Printf.sprintf "program%d" !n in
                  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 (Filename.concat output file) (fun c -> output_string c bytes);
                  let arguments =
                    if words = [] then "-"
                    else begin
                      let named = file ^ ".args" in
                      Out_channel.with_open_bin (Filename.concat output named) (fun c -> List.iter (fun w -> output_string c (w ^ "\n")) words);
                      named
                    end
                  in
                  Buffer.add_string rows (Printf.sprintf "%s\t%s\t%s\n" file oracle arguments);
                  match stated_heap_cap text with
                  | Ok None -> ()
                  | Error why -> incr differ; Printf.printf "DIFFER %s: %s\n" program why
                  | Ok (Some heap_cap) -> (
                      match X86_lowering.Program_executable.compiled ~heap_cap ~file:(Filename.basename program) text with
                      | Compiled { bytes; _ } ->
                          let capped = file ^ "-capped" in
                          Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 (Filename.concat output capped) (fun c -> output_string c bytes);
                          Buffer.add_string rows (Printf.sprintf "%s\t%s\t%s\n" capped oracle arguments)
                      | _ -> incr differ; Printf.printf "DIFFER %s: its build at its stated check heap is not compiled\n" program))
        runs;
      let verdicts_text = String.concat "" (List.sort compare !verdicts) in
      Out_channel.with_open_bin (Filename.concat output "x86_verdicts.txt") (fun c -> output_string c verdicts_text);
      let held_verdicts = Filename.concat oracles "x86_verdicts.txt" in
      if (if Sys.file_exists held_verdicts then In_channel.with_open_bin held_verdicts In_channel.input_all else "") <> verdicts_text
      then begin
        incr differ;
        print_endline "DIFFER oracles/wasm/x86_verdicts.txt: this run's is not the held one (take=1 writes it)"
      end;
      Printf.printf "X86 CENSUS: %d of %d programs' traps equal to wasm's, each Checked with its branch\n" (!census_compared - !census_differ) !census_compared;
      Out_channel.with_open_bin (Filename.concat output "manifest.txt") (fun c ->
          Printf.fprintf c "total %d refused %d differ %d census-differ %d\n%s" !n !refused !differ !census_differ (Buffer.contents rows))
  | _ -> prerr_endline "usage: compare_x86_programs <oracles/wasm> <out folder>"; exit 2
