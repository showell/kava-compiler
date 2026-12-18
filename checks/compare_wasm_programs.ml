(* The wasm programs' compare, its compiling half (scripts/wasm_programs_compare.shale):
   every `.wasm-run` oracle under oracles/wasm/programs/ and
   oracles/wasm/extra/, its program (its one source, Corpus) compiled by
   Program_module. The oracles' counts are held first: oracles/wasm/MANIFEST's
   `runs` against the `.wasm-run` files under programs/, and
   oracles/wasm/extra/MANIFEST, one program a line, against extra/'s, so a
   missing oracle fails the compare. A module is written to the output
   folder and named in its manifest.txt with the oracle's path and its
   poisoned build (Strings_runtime's Poisoning free, the wasm design's F7),
   for checks/wasm_programs.mjs to run and hold, with its pages after the
   run; a poisoned build that fails is a difference; a refusal is counted by its
   reason. Kava refusing a program that has a run oracle, and the lowering
   stopping on kava's bug (a Failure: Node_kinds' coverage gate, a kind
   disagreeing), are differences, listed. The manifest's first line is
   `total <T> refused <R> kava-refused <K> kava-bugs <B> census-differ <C>`.
   Each compiled program's trap census (Lower_traps) is a line of
   oracles/wasm/census.txt, held byte for byte so a dropped trap can't
   pass, and its count is held to the middle oracle's `.proved` trap count
   where one exists; the totals print as the TRAPS line. Each module's size
   and md5 are a line of oracles/wasm/modules.txt, held byte for byte too. Prints the
   refusals' counts by reason. Every program with a `.wasm-refusal` oracle
   (the Roc's refusal, whose words are not ours) is compiled too, so a
   crash there is a difference: its outcome, our refusal's text, kava's
   refusal or "compiled", is a line of oracles/wasm/refusals.txt, held
   byte for byte; the totals print as the REFUSALS line.

   Exports (W6b): a program compiles with the exports its MANIFEST
   `canvas-module` row names, or its own `// exports: a,b` line (a plant),
   else none. Every canvas module's export section, rendered one export a
   line, is held to its `.wasm-exports` byte for byte (the EXPORTS line);
   each module with exports is written with its strip (kava's strip mode,
   node's side) and named in pages.txt, for checks/wasm_pages.mjs to drive
   both as the page does and hold each call's answer equal.

   Counts (W7): every program with a Roc count (`.wasm-counted`, under
   programs/) is also written counted (wasm/counter.ml, Counter.roc's rule)
   and named in counted.txt, for checks/wasm_counted.mjs to run and hold
   at or below the Roc's count, but for oracles/wasm/count_exceptions.txt's
   rows; the races' counts are reported apart, not held. counted.txt also
   carries the hand count (below), wasm/counted.shale's ported. Usage:
   compare_wasm_programs <oracles/wasm> <out folder>. *)

open Wasm_backend

(* The files under [folder] ending in [suffix], sorted, in one walk. *)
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

(* The corpus programs oracles/middle holds no copy of, each with why: its
   census is held to typing's own list, as an extra plant's is. The one
   allow-list; any other program with no `.proved` is a difference. *)
let programs_middle_lacks =
  [ (* The squares race's wasm contestant, the race's own program (benchmark_kava_programs/); middle holds the seed's pieces, benchmark_races/squares/. *)
    "benchmark_kava_programs/squares_race.kava";
    (* The canvas digests, each assembled from its scene's parts (the MANIFEST's canvas-module
       rows); middle holds the parts (canvas/queens/queens.kava, ...), not the assembled program. *)
    "canvas/campfire_digest.kava";
    "canvas/corner_digest.kava";
    "canvas/queens_digest.kava" ]

(* Where [needle] first starts in [s], or None. *)
let substring_at s needle =
  let n = String.length needle and m = String.length s in
  let rec look i = if i + n > m then None else if String.sub s i n = needle then Some i else look (i + 1) in
  look 0

(* A string as a JSON string. *)
let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 0x20 -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* The words of [s], split on any whitespace, as the Roc's
   wasm/programs.shale splits an `// arguments:` line. *)
let words_of_text s =
  let spaced = String.map (fun c -> match c with '\t' | '\n' | '\r' | '\011' | '\012' -> ' ' | c -> c) s in
  List.filter (( <> ) "") (String.split_on_char ' ' spaced)

(* A program's arguments, as the JSON list checks/wasm_programs.mjs reads,
   from its first two lines alone (the Roc's rule; a comment further down
   is the program's own): its `// arguments-json: [...]` line (an argument
   with a space), or its `// arguments: a b` line (words split on any
   whitespace), or its untyped twin's (a
   kava/tests/wasm port's original under wasm/tests, which keeps the line),
   or the MANIFEST's `race-input` for it; else none. *)
let program_arguments ~races source =
  let arguments_line path =
    if not (Sys.file_exists (Corpus.source path)) then None
    else
      List.find_map
        (fun line ->
          match String.starts_with ~prefix:"// arguments-json:" line, String.starts_with ~prefix:"// arguments:" line with
          | true, _ -> Some (String.trim (String.sub line 18 (String.length line - 18)))
          | _, true ->
              let words = words_of_text (String.sub line 13 (String.length line - 13)) in
              Some ("[" ^ String.concat "," (Long_lists.map json_string words) ^ "]")
          | _ -> None)
        (List.filteri (fun i _ -> i < 2) (file_lines (Corpus.source path)))
  in
  let twin =
    let marker = "/kava/tests/wasm/" in
    match substring_at source marker with
    | Some at ->
        Some (String.sub source 0 at ^ "/wasm/tests/" ^ String.sub source (at + String.length marker) (String.length source - at - String.length marker))
    | None -> None
  in
  match arguments_line source with
  | Some json -> json
  | None -> (
      match Option.bind twin arguments_line with
      | Some json -> json
      | None -> (
          match List.find_opt (fun (path, _) -> Filename.check_suffix source ("/" ^ path)) races with
          | Some (_, words) -> "[" ^ String.concat "," (Long_lists.map json_string words) ^ "]"
          | None -> "[]"))

(* The canvas modules, from the MANIFEST's `canvas-module` rows
   (Oracle_texts.canvas_modules, their one reading). *)
type canvas = Oracle_texts.canvas = { canvas_name : string; input : string; canvas_exports : string list; canvas_keep : string list }

let canvas_modules = Oracle_texts.canvas_modules

(* A plant's header line starting [prefix], among its leading `//` lines:
   the rest of it, trimmed. *)
let header_value path prefix =
  let rec look = function
    | line :: rest when String.starts_with ~prefix:"//" line ->
        if String.starts_with ~prefix line then Some (String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix)))
        else look rest
    | _ -> None
  in
  look (file_lines (Corpus.source path))

(* The exports a program compiles with: its canvas row's, else its
   `// exports: a,b` line's, else none. *)
let program_exports canvases source =
  match List.find_opt (fun c -> c.input = source) canvases with
  | Some c -> c.canvas_exports
  | None -> (
      match header_value source "// exports:" with
      | Some names -> List.filter (( <> ) "") (Long_lists.map String.trim (String.split_on_char ',' names))
      | None -> [])

(* A plant's `// export-calls-json:` line read as JSON, enough of it for
   its frames: a number or a literal is kept as its text, and a string's
   backslash keeps the character after it. *)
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

(* The keep set a plant's page calls derive: the exports called in its
   frames with `"keep": true` (wasm_pages.mjs sets the heap back to
   `_start`'s mark for those and keeps their answers), each once, in the
   order met; none for a plant with no such frame. *)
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

(* The keep set a program compiles with: its canvas row's, else its calls'
   (keep_of_calls), else none. *)
let program_keep canvases source ~calls =
  match List.find_opt (fun c -> c.input = source) canvases with
  | Some c -> c.canvas_keep
  | None -> if calls = "" then [] else keep_of_calls calls

(* The hand count, roc-js-interpreter wasm/counted.shale's ported: LOOP at
   each of [hand_trips] counted, held to [hand_once] + [hand_per_trip] n
   plus what printing n costs, measured as `console.log(n);`'s count less
   its `_start`'s own [hand_print_main] (f64.const n, local.set, local.get,
   call). LOOP's `i` is a top-level binding, so a global (global 2), and
   its `i++` traps past 2^31 - 1; the lowering makes its `_start`

     i64.const 0, global.set 2, block, loop                         entry, 4
     global.get 2, i64.const n, i64.lt_s, i32.eqz, br_if 1           test, 5
     block, global.get 2, i64.const 1, i64.add, local.tee 0,
       i64.const 2^31, i64.add, i64.const 2^32 - 1, i64.gt_u, if     step, 10
     (the trap's arguments and call, unreachable; end), which a loop in
       range never runs
     local.get 0, global.set 2, end                         the if's end, 3
     br 0                                                 the block's end, 1
     end, end                    the loop's and the block's, each one, never run
     global.get 2, f64.convert_i64_s, local.set 1, local.get 1,
       call print_number                                             exit, 5

   Counter's blocks start after the `loop`, the `br_if`, each `if`, the
   `unreachable`, each `end` and the `br`. The test runs n + 1 times; the
   step, the if's end and the `br` n times; the loop is left only by the
   `br_if`, whose label is the outer block's. So n trips run 4 + 5 (n + 1)
   + 14 n + 5, that is 14 + 19 n (21 n before the range check became one
   unsigned compare, Lower_traps.range_checked_with). The Roc's module of
   the same program runs 18 + 21 n (counted.shale), its `i` a local and
   its main ending in a `return`. These constants are the lowering's code for this loop: a
   change to wasm/lowering that changes that code changes them, worked out
   again here by hand. *)
let hand_loop = "let i: i32 = 0; while (i < TRIPS) { i++; } console.log(i);"
let hand_once = 14
let hand_per_trip = 19
let hand_print_main = 4
let hand_trips = [ 0; 1; 10; 1000 ]

(* [hand_loop] with [trips] for TRIPS. *)
let hand_source trips =
  let marker = "TRIPS" in
  match substring_at hand_loop marker with
  | Some at ->
      String.sub hand_loop 0 at ^ string_of_int trips
      ^ String.sub hand_loop (at + String.length marker) (String.length hand_loop - at - String.length marker)
  | None -> failwith "hand_loop has no TRIPS"

(* The module of [text], counted when [counted], written to [output]/[name];
   or a stop. *)
let hand_written ~output ~counted name text =
  match Wasm_lowering.Program_module.compiled ~file:"loop.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled compiled ->
      let bytes = if counted then Encode.module_bytes (Counter.counted_module compiled.wasm) else compiled.bytes in
      Out_channel.with_open_bin (Filename.concat output name) (fun c -> output_string c bytes)
  | Kava_refused why -> stop ("the hand count's program is refused by kava: " ^ why)
  | Lowering_refused refusal -> stop ("the hand count's program is not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)

(* A module's export section in `.wasm-exports`' form (Oracle_texts). *)
let export_lines = Oracle_texts.export_lines

(* The same program built with the poisoned free (Strings_runtime's
   Poisoning; the wasm design's F7), lowered from the plain build's read of
   the text (kava's read doesn't depend on the free): its bytes, which must
   run as the plain module does; or why not, a difference. *)
let poisoned_bytes ~exports ~keep source (compiled : Wasm_lowering.Program_module.compiled_module) =
  match Wasm_lowering.Program_module.module_of_read ~file:(Filename.basename source) ~exports ~keep ~free_body:Poisoning compiled.read with
  | Ok (m, _, _) -> Ok (Encode.module_bytes m)
  | Error refusal -> Error ("its poisoned build is not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)
  | exception (Failure why | Invalid_argument why) -> Error ("its poisoned build stopped: " ^ why)

(* A module a page calls, written beside its strip, its export lines
   (`p_<name>.exports`) and its poisoned build (`z_<name>.wasm`), and its
   pages.txt row: `<name> <module> <strip> <calls> <integer answers>
   <poisoned module> <keep>`, the calls a plant's `// export-calls-json:` line,
   `-` for a canvas module (the harness holds the page's own), the
   exports whose integer answer crosses as an f64, comma-separated, and the
   keep set it was compiled with, comma-separated (the harness holds its
   keep frames' calls to it). *)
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
      let runs_held =
        List.find_map
          (fun line -> match String.split_on_char '\t' line with [ "runs"; n ] -> int_of_string_opt n | _ -> None)
          (file_lines (Filename.concat oracles "MANIFEST"))
      in
      (match runs_held with
       | Some n when n = List.length programs -> ()
       | Some n -> stop (Printf.sprintf "oracles/wasm/MANIFEST holds %d runs, and programs/ has %d .wasm-run files" n (List.length programs))
       | None -> stop "oracles/wasm/MANIFEST names no `runs` count");
      let extra_folder = Filename.concat oracles "extra" in
      let extra = oracles_under extra_folder in
      let listed =
        List.filter_map
          (fun line -> if line = "" then None else Some (Filename.concat extra_folder (line ^ ".wasm-run")))
          (file_lines (Filename.concat extra_folder "MANIFEST"))
      in
      if List.sort compare listed <> extra then
        stop "oracles/wasm/extra/MANIFEST and the extra folder's .wasm-run files differ";
      let runs = Long_lists.append programs extra in
      let canvases = canvas_modules oracles in
      let pages = Buffer.create 1024 in
      let pages_differ = ref 0 in
      (* The races' inputs: `race-input <name> <path> <file> <input words>`. *)
      let races =
        List.filter_map
          (fun line ->
            match String.split_on_char '\t' line with
            | [ "race-input"; _; path; _; input ] -> Some (path, List.filter (( <> ) "") (String.split_on_char ' ' input))
            | _ -> None)
          (file_lines (Filename.concat oracles "MANIFEST"))
      in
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
              (* A plant with exports is also driven as a page drives it. *)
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
              (* Its poisoned build beside it, run and held the same. *)
              let poisoned_name = Printf.sprintf "z%03d.wasm" i in
              (match poisoned_bytes ~exports ~keep source compiled with
               | Ok poisoned -> Out_channel.with_open_bin (Filename.concat output poisoned_name) (fun c -> output_string c poisoned)
               | Error why -> incr kava_bugs; Printf.printf "DIFFER %s: %s\n" source why);
              Buffer.add_string manifest (Printf.sprintf "%s\t%s\t%s\t%s\n" name run (program_arguments ~races source) poisoned_name);
              (* A program with the Roc's count is written counted too. *)
              let counted_oracle = source ^ ".wasm-counted" in
              if Sys.file_exists counted_oracle then begin
                let counted_name = Printf.sprintf "c%03d.wasm" i in
                Out_channel.with_open_bin (Filename.concat output counted_name) (fun c ->
                    output_string c (Encode.module_bytes (Counter.counted_module compiled.wasm)));
                let kind = if List.exists (fun (path, _) -> Filename.check_suffix source ("/" ^ path)) races then "race" else "program" in
                let program =
                  if String.starts_with ~prefix:programs_prefix source then
                    String.sub source (String.length programs_prefix) (String.length source - String.length programs_prefix)
                  else source
                in
                Buffer.add_string counted_rows
                  (Printf.sprintf "%s\t%s\t%s\t%s\t%s\t%s\n" kind counted_name program counted_oracle run (program_arguments ~races source))
              end;
              Buffer.add_string census_lines
                (Printf.sprintf "%s\t%d traps: %d checked, %d kept, %d elided\n" source census.traps census.checked census.kept census.elided);
              Buffer.add_string module_lines (Printf.sprintf "%s\t%d bytes, md5 %s\n" source (String.length bytes) (Digest.to_hex (Digest.string bytes)));
              total := { !total with traps = !total.traps + census.traps; checked = !total.checked + census.checked; kept = !total.kept + census.kept; elided = !total.elided + census.elided };
              (* The traps the census should hold: for a corpus program, the
                 middle oracle's `.proved` count less its expects' (an
                 oracle independent of this run; one missing is a
                 difference); for an extra plant, which has no `.proved`,
                 typing's own list, as for the programs named in
                 [programs_middle_lacks]. Every one must have an outcome. *)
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
      (* The census held to oracles/wasm/census.txt, byte for byte; the
         folder gets this run's, to see or to take as the new census. *)
      let census_text = Buffer.contents census_lines in
      Out_channel.with_open_bin (Filename.concat output "census.txt") (fun c -> output_string c census_text);
      let held_census = Filename.concat oracles "census.txt" in
      let held_text = if Sys.file_exists held_census then In_channel.with_open_bin held_census In_channel.input_all else "" in
      if held_text <> census_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/census.txt: this run's census (%s) is not the held one\n"
          (Filename.concat output "census.txt")
      end;
      (* The programs refused "not compiled yet" held to
         oracles/wasm/lowering_refused.txt, one line each (its path and the
         refusal's reason), byte for byte: a program that stops compiling,
         or a new plant refused, is a difference until its line is taken,
         and gates_derived.shale counts the WASM RUNS line from it. *)
      let lowering_refused_text = String.concat "" (List.sort compare !lowering_refused_lines) in
      Out_channel.with_open_bin (Filename.concat output "lowering_refused.txt") (fun c -> output_string c lowering_refused_text);
      let held_lowering_refused = Filename.concat oracles "lowering_refused.txt" in
      if (if Sys.file_exists held_lowering_refused then In_channel.with_open_bin held_lowering_refused In_channel.input_all else "") <> lowering_refused_text
      then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/lowering_refused.txt: this run's (%s) is not the held one\n" (Filename.concat output "lowering_refused.txt")
      end;
      (* Each module's bytes held to oracles/wasm/modules.txt (its size and
         md5), so a change to what the lowering writes names every program
         it moves; the folder gets this run's, to see or to take. *)
      let module_text = Buffer.contents module_lines in
      Out_channel.with_open_bin (Filename.concat output "modules.txt") (fun c -> output_string c module_text);
      let held_modules = Filename.concat oracles "modules.txt" in
      let held_module_text = if Sys.file_exists held_modules then In_channel.with_open_bin held_modules In_channel.input_all else "" in
      if held_module_text <> module_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/modules.txt: this run's modules (%s) are not the held ones\n" (Filename.concat output "modules.txt")
      end;
      (* Each entry of programs_middle_lacks names a program compiled here:
         an entry that names none is stale, a difference. *)
      List.iter
        (fun relative ->
          if not (List.mem relative !lacked_seen) then begin
            incr census_differ;
            Printf.printf "DIFFER programs_middle_lacks: %s names no compiled program\n" relative
          end)
        programs_middle_lacks;
      (* The `.wasm-refusal` programs: each compiled, its outcome held. *)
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
      if (if Sys.file_exists held_refusals then In_channel.with_open_bin held_refusals In_channel.input_all else "") <> refusals_text then begin
        incr census_differ;
        Printf.printf "DIFFER oracles/wasm/refusals.txt: this run's (%s) is not the held one\n" (Filename.concat output "refusals.txt")
      end;
      Printf.printf "REFUSALS: %d programs the Roc refuses, each held: %d refused not compiled yet, %d refused by kava, %d compiled\n"
        (!lowering_refused + !kava_refused_too + !compiled_too) !lowering_refused !kava_refused_too !compiled_too;
      Printf.printf "TRAPS: %d of %d recorded; %d checked, %d kept; 0 moved, %d elided\n" (!total.checked + !total.kept + !total.elided)
        !expected_traps !total.checked !total.kept !total.elided;
      (* Each canvas module compiled with its exports: its export section
         held to its `.wasm-exports`; one with exports written as a page's. *)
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
      (* The hand count's modules: LOOP counted (twice run) and plain, and
         `console.log(n);` counted, at each trip count. *)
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
          Printf.fprintf c "rule\t%d\t%d\t%d\t%s\t%d\n%s" hand_once hand_per_trip hand_print_main
            (Filename.concat oracles "count_exceptions.txt")
            (List.length (files_under ~suffix:".wasm-counted" (Filename.concat oracles "programs")))
            (Buffer.contents counted_rows));
      Out_channel.with_open_bin (Filename.concat output "manifest.txt") (fun c ->
          Printf.fprintf c "total %d refused %d kava-refused %d kava-bugs %d census-differ %d\n%s" (List.length runs) !refused
            !kava_refused !kava_bugs !census_differ (Buffer.contents manifest))
  | _ -> prerr_endline "usage: compare_wasm_programs <oracles/wasm> <out folder>"; exit 2
