open Wasm_backend

let files_under ~suffix folder =
  let rec walk folder found =
    let entries = Sys.readdir folder in
    Array.sort compare entries;
    Array.fold_left
      (fun found entry ->
        let path = Filename.concat folder entry in
        if Sys.is_directory path then walk path found
        else if Filename.check_suffix entry suffix then path :: found
        else found)
      found entries
  in
  List.rev (walk folder [])

let oracles_under = files_under ~suffix:".wasm-run"

let file_lines path = String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all)

let stop why = prerr_endline ("compare_wasm_programs: " ^ why); exit 1

let programs_middle_lacks =
  [
    "benchmark_kava_programs/squares_race.kava";
    "canvas/campfire_digest.kava";
    "canvas/corner_digest.kava";
    "canvas/queens_digest.kava" ]

let substring_at s needle =
  let n = String.length needle and m = String.length s in
  let rec look i = if i + n > m then None else if String.sub s i n = needle then Some i else look (i + 1) in
  look 0

let program_arguments ~races source = Program_arguments.json (Program_arguments.of_program ~races source)

type canvas = Oracle_texts.canvas = { canvas_name : string; input : string; canvas_exports : string list; canvas_keep : string list }

let canvas_modules = Oracle_texts.canvas_modules

let header_value path prefix =
  let rec look = function
    | line :: rest when String.starts_with ~prefix:"//" line ->
        if String.starts_with ~prefix line then Some (String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix)))
        else look rest
    | _ -> None
  in
  look (file_lines (Corpus.source path))

let program_exports canvases source =
  match List.find_opt (fun c -> c.input = source) canvases with
  | Some c -> c.canvas_exports
  | None -> (
      match header_value source "// exports:" with
      | Some names -> List.filter (( <> ) "") (Long_lists.map String.trim (String.split_on_char ',' names))
      | None -> [])

type json = Literal of string | Text of string | Items of json list | Fields of (string * json) list

let json_value text =
  let n = String.length text in
  let at = ref 0 in
  let stop why = failwith (Printf.sprintf "the export-calls-json line `%s`: %s at character %d" text why !at) in
  let rec skip () = if !at < n && (text.[!at] = ' ' || text.[!at] = '\t') then (incr at; skip ()) in
  let expect c = skip (); if !at < n && text.[!at] = c then incr at else stop (Printf.sprintf "no `%c`" c) in
  let text_at () =
    expect '"';
    let b = Buffer.create 16 in
    while !at < n && text.[!at] <> '"' do
      if text.[!at] = '\\' && !at + 1 < n then (Buffer.add_char b text.[!at + 1]; at := !at + 2)
      else (Buffer.add_char b text.[!at]; incr at)
    done;
    expect '"';
    Buffer.contents b
  in
  let rec value () =
    skip ();
    if !at >= n then stop "no value"
    else
      match text.[!at] with
      | '"' -> Text (text_at ())
      | '[' ->
          incr at;
          skip ();
          if !at < n && text.[!at] = ']' then (incr at; Items [])
          else
            let items = ref [ value () ] in
            skip ();
            while !at < n && text.[!at] = ',' do incr at; items := value () :: !items; skip () done;
            expect ']';
            Items (List.rev !items)
      | '{' ->
          incr at;
          skip ();
          if !at < n && text.[!at] = '}' then (incr at; Fields [])
          else
            let field () = let name = text_at () in expect ':'; (name, value ()) in
            let fields = ref [ field () ] in
            skip ();
            while !at < n && text.[!at] = ',' do incr at; skip (); fields := field () :: !fields; skip () done;
            expect '}';
            Fields (List.rev !fields)
      | _ ->
          let start = !at in
          while !at < n && not (String.contains ",]} \t" text.[!at]) do incr at done;
          if !at = start then stop "no value" else Literal (String.sub text start (!at - start))
  in
  let v = value () in
  skip ();
  if !at <> n then stop "text past the value" else v

let keep_of_calls text =
  let frames = match json_value text with Items frames -> frames | _ -> failwith ("the export-calls-json line `" ^ text ^ "` is not a list of frames") in
  let met = Hashtbl.create 8 in
  List.rev
    (List.fold_left
       (fun keep frame ->
         match frame with
         | Fields fields when List.assoc_opt "keep" fields = Some (Literal "true") -> (
             match List.assoc_opt "calls" fields with
             | Some (Items calls) ->
                 List.fold_left
                   (fun keep call ->
                     match call with
                     | Items (Text name :: _) when not (Hashtbl.mem met name) -> Hashtbl.replace met name (); name :: keep
                     | Items (Text _ :: _) -> keep
                     | _ -> failwith ("the export-calls-json line `" ^ text ^ "` has a call that is not [name, arguments, ...]"))
                   keep calls
             | _ -> failwith ("the export-calls-json line `" ^ text ^ "` has a frame with no list of calls"))
         | Fields _ -> keep
         | _ -> failwith ("the export-calls-json line `" ^ text ^ "` has a frame that is not an object"))
       [] frames)

let program_keep canvases source ~calls =
  match List.find_opt (fun c -> c.input = source) canvases with
  | Some c -> c.canvas_keep
  | None -> if calls = "" then [] else keep_of_calls calls

let hand_loop = "let i: i32 = 0; while (i < TRIPS) { i++; } console.log(i);"
let hand_once = 14
let hand_per_trip = 19
let hand_print_main = 4
let hand_trips = [ 0; 1; 10; 1000 ]

let hand_source trips =
  let marker = "TRIPS" in
  match substring_at hand_loop marker with
  | Some at ->
      String.sub hand_loop 0 at ^ string_of_int trips
      ^ String.sub hand_loop (at + String.length marker) (String.length hand_loop - at - String.length marker)
  | None -> failwith "hand_loop has no TRIPS"

let hand_written ~output ~counted name text =
  match Wasm_lowering.Program_module.compiled ~file:"loop.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled compiled ->
      let bytes = if counted then Encode.module_bytes (Counter.counted_module compiled.wasm) else compiled.bytes in
      Out_channel.with_open_bin (Filename.concat output name) (fun c -> output_string c bytes)
  | Kava_refused why -> stop ("the hand count's program is refused by kava: " ^ why)
  | Lowering_refused refusal -> stop ("the hand count's program is not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)

let export_lines = Oracle_texts.export_lines

let poisoned_bytes ~exports ~keep source (compiled : Wasm_lowering.Program_module.compiled_module) =
  match Wasm_lowering.Program_module.module_of_read ~file:(Filename.basename source) ~exports ~keep ~free_body:Poisoning compiled.read with
  | Ok (m, _, _) -> Ok (Encode.module_bytes m)
  | Error refusal -> Error ("its poisoned build is not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)
  | exception (Failure why | Invalid_argument why) -> Error ("its poisoned build stopped: " ^ why)

let page_written ~output ~pages ~name ~calls ~exports ~keep source (compiled : Wasm_lowering.Program_module.compiled_module) =
  let typed = compiled.read.typed in
      match poisoned_bytes ~exports ~keep source compiled with
      | Error why -> Error why
      | Ok poisoned ->
      let module_file = "p_" ^ name ^ ".wasm" and strip_file = "p_" ^ name ^ ".js" in
      let poisoned_file = "z_" ^ name ^ ".wasm" in
      Out_channel.with_open_bin (Filename.concat output poisoned_file) (fun c -> output_string c poisoned);
      Out_channel.with_open_bin (Filename.concat output module_file) (fun c -> output_string c compiled.bytes);
      Out_channel.with_open_bin (Filename.concat output strip_file) (fun c -> output_string c (Middle.Kava_output.strip typed));
      Out_channel.with_open_bin (Filename.concat output ("p_" ^ name ^ ".exports")) (fun c -> output_string c (export_lines compiled.wasm));
      Buffer.add_string pages
        (Printf.sprintf "%s\t%s\t%s\t%s\t%s\t%s\t%s\n" name module_file strip_file calls (String.concat "," compiled.integer_answers) poisoned_file (String.concat "," keep));
      Ok ()

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let programs = oracles_under (Filename.concat oracles "programs") in
      let extra_folder = Filename.concat oracles "extra" in
      let extra = oracles_under extra_folder in
      let runs = Long_lists.append programs extra in
      let canvases = canvas_modules oracles in
      let pages = Buffer.create 1024 in
      let pages_differ = ref 0 in
      let races = Program_arguments.races oracles in
      let reasons = Hashtbl.create 16 in
      let manifest = Buffer.create 4096 in
      let refused = ref 0 and kava_refused = ref 0 and kava_bugs = ref 0 and census_differ = ref 0 in
      let lowering_refused_lines = ref [] in
      let census_lines = Buffer.create 4096 in
      let module_lines = Buffer.create 4096 in
      let counted_rows = Buffer.create 4096 in
      let lacked_seen = ref [] in
      let total = ref { Lowering_facts.Trap_census.traps = 0; checked = 0; kept = 0; elided = 0; trap_outcomes = [] } in
      let expected_traps = ref 0 in
      let middle_programs = Filename.concat (Filename.dirname oracles) "middle/programs" in
      let programs_prefix = Filename.concat oracles "programs/" in
      List.iteri
        (fun i run ->
          let source = Filename.chop_suffix run ".wasm-run" in
          let text = Corpus.read_source source in
          let exports = program_exports canvases source in
          let calls = Option.value ~default:"" (header_value source "// export-calls-json:") in
          match program_keep canvases source ~calls with
          | exception Failure why -> incr pages_differ; Printf.printf "DIFFER %s: %s\n" source why
          | keep ->
          match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) ~exports ~keep ~free_body:Listing text with
          | exception (Failure why | Invalid_argument why) ->
              incr kava_bugs;
              Printf.printf "DIFFER %s: %s\n" source why
          | Compiled ({ bytes; census; expect_traps; _ } as compiled) ->
              (if exports <> [] && not (List.exists (fun c -> c.input = source) canvases) then
                 let name = Filename.chop_suffix (Filename.basename source) ".kava" in
                 if calls = "" then begin
                   incr pages_differ;
                   Printf.printf "DIFFER %s: a plant with exports has no `// export-calls-json:` line\n" source
                 end
                 else
                   match page_written ~output ~pages ~name ~calls ~exports ~keep source compiled with
                   | Ok () -> ()
                   | Error why -> incr pages_differ; Printf.printf "DIFFER %s: no strip: %s\n" source why);
              let name = Printf.sprintf "m%03d.wasm" i in
              Out_channel.with_open_bin (Filename.concat output name) (fun c -> output_string c bytes);
              let poisoned_name = Printf.sprintf "z%03d.wasm" i in
              (match poisoned_bytes ~exports ~keep source compiled with
               | Ok poisoned -> Out_channel.with_open_bin (Filename.concat output poisoned_name) (fun c -> output_string c poisoned)
               | Error why -> incr kava_bugs; Printf.printf "DIFFER %s: %s\n" source why);
              Buffer.add_string manifest (Printf.sprintf "%s\t%s\t%s\t%s\n" name run (program_arguments ~races source) poisoned_name);
              let counted_oracle = source ^ ".wasm-counted" in
              if Sys.file_exists counted_oracle then begin
                let counted_name = Printf.sprintf "c%03d.wasm" i in
                Out_channel.with_open_bin (Filename.concat output counted_name) (fun c ->
                    output_string c (Encode.module_bytes (Counter.counted_module compiled.wasm)));
                Buffer.add_string counted_rows
                  (Printf.sprintf "%s\t%s\t%s\t%s\n" counted_name counted_oracle run (program_arguments ~races source))
              end;
              Buffer.add_string census_lines
                (Printf.sprintf "%s\t%d traps: %d checked, %d kept, %d elided\n" source census.traps census.checked census.kept census.elided);
              Buffer.add_string module_lines (Printf.sprintf "%s\t%d bytes, md5 %s\n" source (String.length bytes) (Digest.to_hex (Digest.string bytes)));
              total := { !total with traps = !total.traps + census.traps; checked = !total.checked + census.checked; kept = !total.kept + census.kept; elided = !total.elided + census.elided };
              let relative_to_programs =
                if String.starts_with ~prefix:programs_prefix source then
                  Some (String.sub source (String.length programs_prefix) (String.length source - String.length programs_prefix))
                else None
              in
              let expected =
                match relative_to_programs with
                | Some relative when List.mem relative programs_middle_lacks -> lacked_seen := relative :: !lacked_seen; census.traps
                | None -> census.traps
                | Some relative -> begin
                  let proved = Filename.concat middle_programs (relative ^ ".proved") in
                  let held =
                    if not (Sys.file_exists proved) then None
                    else
                      List.find_map
                        (fun line -> match String.split_on_char '\t' line with [ "traps"; n ] -> int_of_string_opt n | _ -> None)
                        (file_lines proved)
                  in
                  match held with
                  | Some n -> n - expect_traps
                  | None ->
                      incr census_differ;
                      Printf.printf "DIFFER %s: no `.proved` trap count at %s\n" source proved;
                      census.traps
                end
              in
              expected_traps := !expected_traps + expected;
              let recorded = census.checked + census.kept + census.elided in
              if expected <> census.traps || recorded <> expected then begin
                incr census_differ;
                Printf.printf "DIFFER %s: %d of %d traps recorded (%d checked, %d kept, %d elided); typing gave the lowering %d\n" source
                  recorded expected census.checked census.kept census.elided census.traps
              end
          | Kava_refused why ->
              incr kava_refused;
              Printf.printf "DIFFER %s: kava refused it: %s\n" source why
          | Lowering_refused refusal ->
              incr refused;
              let what = refusal.what in
              lowering_refused_lines := Printf.sprintf "%s\t%s\n" source what :: !lowering_refused_lines;
              Hashtbl.replace reasons what (1 + Option.value ~default:0 (Hashtbl.find_opt reasons what)))
        runs;
      let sorted = List.sort (fun (_, a) (_, b) -> compare b a) (Hashtbl.fold (fun k v l -> (k, v) :: l) reasons []) in
      List.iter (fun (what, n) -> Printf.printf "refused %d: not compiled yet: %s\n" n what) sorted;
      let census_text = Buffer.contents census_lines in
      Out_channel.with_open_bin (Filename.concat output "census.txt") (fun c -> output_string c census_text);
      let held_census = Filename.concat oracles "census.txt" in
      let held_text = if Sys.file_exists held_census then In_channel.with_open_bin held_census In_channel.input_all else "" in
      if held_text <> census_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/census.txt: this run's census (%s) is not the held one\n"
          (Filename.concat output "census.txt")
      end;
      let lowering_refused_text = String.concat "" (List.sort compare !lowering_refused_lines) in
      Out_channel.with_open_bin (Filename.concat output "lowering_refused.txt") (fun c -> output_string c lowering_refused_text);
      let held_lowering_refused = Filename.concat oracles "lowering_refused.txt" in
      if (if Sys.file_exists held_lowering_refused then In_channel.with_open_bin held_lowering_refused In_channel.input_all else "") <> lowering_refused_text
      then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/lowering_refused.txt: this run's (%s) is not the held one\n" (Filename.concat output "lowering_refused.txt")
      end;
      let module_text = Buffer.contents module_lines in
      Out_channel.with_open_bin (Filename.concat output "modules.txt") (fun c -> output_string c module_text);
      let held_modules = Filename.concat oracles "modules.txt" in
      let held_module_text = if Sys.file_exists held_modules then In_channel.with_open_bin held_modules In_channel.input_all else "" in
      if held_module_text <> module_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/modules.txt: this run's modules (%s) are not the held ones\n" (Filename.concat output "modules.txt")
      end;
      List.iter
        (fun relative ->
          if not (List.mem relative !lacked_seen) then begin
            incr census_differ;
            Printf.printf "DIFFER programs_middle_lacks: %s names no compiled program\n" relative
          end)
        programs_middle_lacks;
      let refusal_lines = Buffer.create 4096 in
      let lowering_refused = ref 0 and kava_refused_too = ref 0 and compiled_too = ref 0 in
      List.iter
        (fun oracle ->
          let source = Filename.chop_suffix oracle ".wasm-refusal" in
          let text = Corpus.read_source source in
          let outcome =
            match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) ~exports:[] ~keep:[] ~free_body:Listing text with
            | exception (Failure why | Invalid_argument why) ->
                incr kava_bugs;
                Printf.printf "DIFFER %s: %s\n" source why;
                "crashed: " ^ why
            | Compiled _ -> incr compiled_too; "compiled"
            | Kava_refused why -> incr kava_refused_too; "kava refused: " ^ why
            | Lowering_refused refusal -> incr lowering_refused; Wasm_lowering.Lower_refusals.text refusal
          in
          Buffer.add_string refusal_lines (Printf.sprintf "%s\t%s\n" source outcome))
        (files_under ~suffix:".wasm-refusal" (Filename.concat oracles "programs"));
      let refusals_text = Buffer.contents refusal_lines in
      Out_channel.with_open_bin (Filename.concat output "refusals.txt") (fun c -> output_string c refusals_text);
      let held_refusals = Filename.concat oracles "refusals.txt" in
      let held_text = if Sys.file_exists held_refusals then In_channel.with_open_bin held_refusals In_channel.input_all else "" in
      if held_text <> refusals_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/refusals.txt: this run's (%s) is not the held one\n" (Filename.concat output "refusals.txt")
      end;
      let nonblank t = List.filter (fun l -> l <> "") (String.split_on_char '\n' t) in
      let held_lines = nonblank held_text in
      let now_lines = nonblank refusals_text in
      let as_held = List.length (List.filter (fun l -> List.mem l held_lines) now_lines) in
      Printf.printf "REFUSALS: %d of %d programs the Roc refuses have their held outcome (%d refused not compiled yet, %d refused by kava, %d compiled)\n"
        as_held (List.length now_lines) !lowering_refused !kava_refused_too !compiled_too;
      Printf.printf "TRAPS: %d of %d recorded; %d checked, %d kept; 0 moved, %d elided\n" (!total.checked + !total.kept + !total.elided)
        !expected_traps !total.checked !total.kept !total.elided;
      let exports_equal = ref 0 in
      List.iter
        (fun c ->
          let held_at = c.input ^ ".wasm-exports" in
          let held = In_channel.with_open_bin held_at In_channel.input_all in
          let text = Corpus.read_source c.input in
          match Wasm_lowering.Program_module.compiled ~file:(Filename.basename c.input) ~exports:c.canvas_exports ~keep:c.canvas_keep ~free_body:Listing text with
          | exception (Failure why | Invalid_argument why) -> incr pages_differ; Printf.printf "DIFFER %s: %s\n" c.input why
          | Kava_refused why -> incr pages_differ; Printf.printf "DIFFER %s: kava refused it: %s\n" c.input why
          | Lowering_refused refusal ->
              incr pages_differ;
              Printf.printf "DIFFER %s: %s\n" c.input (Wasm_lowering.Lower_refusals.text refusal)
          | Compiled compiled ->
              let got = export_lines compiled.wasm in
              if got = held then incr exports_equal
              else begin
                incr pages_differ;
                Printf.printf "DIFFER %s: the export section\n--- got\n%s--- held\n%s" held_at got held
              end;
              if c.canvas_exports <> [] then
                match page_written ~output ~pages ~name:c.canvas_name ~calls:"-" ~exports:c.canvas_exports ~keep:c.canvas_keep c.input compiled with
                | Ok () -> ()
                | Error why -> incr pages_differ; Printf.printf "DIFFER %s: no strip: %s\n" c.input why)
        canvases;
      Out_channel.with_open_bin (Filename.concat output "pages.txt") (fun c ->
          Printf.fprintf c "exports %d of %d differ %d\n%s" !exports_equal (List.length canvases) !pages_differ (Buffer.contents pages));
      List.iter
        (fun trips ->
          let loop_name = Printf.sprintf "hand-loop-%d.wasm" trips and plain_name = Printf.sprintf "hand-plain-%d.wasm" trips in
          let print_name = Printf.sprintf "hand-print-%d.wasm" trips in
          hand_written ~output ~counted:true loop_name (hand_source trips);
          hand_written ~output ~counted:false plain_name (hand_source trips);
          hand_written ~output ~counted:true print_name (Printf.sprintf "console.log(%d);" trips);
          Buffer.add_string counted_rows (Printf.sprintf "hand\t%d\t%s\t%s\t%s\n" trips loop_name plain_name print_name))
        hand_trips;
      Out_channel.with_open_bin (Filename.concat output "counted.txt") (fun c ->
          Printf.fprintf c "rule\t%d\t%d\t%d\n%s" hand_once hand_per_trip hand_print_main (Buffer.contents counted_rows));
      Out_channel.with_open_bin (Filename.concat output "manifest.txt") (fun c ->
          Printf.fprintf c "total %d refused %d kava-refused %d kava-bugs %d census-differ %d\n%s" (List.length runs) !refused
            !kava_refused !kava_bugs !census_differ (Buffer.contents manifest))
  | _ -> prerr_endline "usage: compare_wasm_programs <oracles/wasm> <out folder>"; exit 2
