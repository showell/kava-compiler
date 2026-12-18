(* Hand-written, not generated. The trap texts' check (U8-b): the words
   Middle.Trap_texts gives each trap, held to oracles we already own, both
   ways, with no new oracle file.

     trap_texts_in_checked.exe <oracles/middle/programs> <oracles/wasm/programs>

   - The checked builds. A `.checked.js` passes each trap's quoted operation
     and place to its helper as two JavaScript strings, `"`+`", "f.kava,
     line 6, column 10"`, and a conversion's place alone. For every program
     with a `.checked.js`, each trap outside its expects
     (Kava_program.read's [program_traps]) has its strings there, written
     by Check_texts.string_literal; and every such string there, a place in
     the program's file with a line and a column, with or without a quoted
     operation before it, is some trap's. A program with no `.checked.js`, its
     `.checked.refusal` judged by Strip_refusals' rule as the strip compare
     judges a strip refusal, is a later layer (U6's cost check or U7's
     contracts) or the port's same refusal (refused alike); any other differs.
     A program with neither was edited since its seed: its checked build
     was the Roc's, and none is compared.
   - The trap runs. Each `.wasm-run` under the wasm oracles that prints a
     `kava: ` line prints one of its program's traps' messages
     (Trap_texts.messages), a conversion's as its text before the value and
     its text after.

   - The plants' trap lines (plant_traps, below): oracles/wasm/extra's,
     read without Trap_texts.

   It prints `trap texts: ...`, `trap runs: ...` and `plant traps: ...`, then the first
   differences, and exits 1 when any program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let differing = ref []
let differ path detail = differing := (path, detail) :: !differing

(* What a trap's patch passes in a checked build: its quoted operation and
   place, its place alone (a conversion), or nothing (a wrapping or keeping
   conversion). *)
type passed = Quoted_and_place of string | Place_alone of string | Nothing_passed

let passed ~file tokens (trap : Middle.Trap.t) =
  let quoted = Middle.Trap_texts.quoted tokens trap in
  let place = Middle.Check_texts.string_literal (Middle.Trap_texts.place_text ~file quoted.place) in
  match Middle.Trap_texts.messages ~file tokens trap with
  | Silent -> Nothing_passed
  | Conversion_message _ -> Place_alone place
  | Overflow_message _ | Remainder_messages _ | Division_messages _ | Power_messages _ | Outside_message _ | Missing_message _ | Length_message _ ->
    Quoted_and_place (Middle.Check_texts.string_literal (Middle.Trap_texts.quoted_text quoted) ^ ", " ^ place)

let is_digits text : bool = text <> "" && String.for_all (fun c -> c >= '0' && c <= '9') text

(* Whether [literal] is a place string, `"<file>, line <n>, column <n>"`. *)
let is_place ~file literal : bool =
  let prefix = "\"" ^ file ^ ", line " in
  String.starts_with ~prefix literal
  && String.ends_with ~suffix:"\"" literal
  &&
  let rest = String.sub literal (String.length prefix) (String.length literal - String.length prefix - 1) in
  match String.split_on_char ',' rest with [ line; column ] -> is_digits line && String.starts_with ~prefix:" column " column && is_digits (String.sub column 8 (String.length column - 8)) | _ -> false

(* Every place string in a checked build, each with the quoted operation
   before it when one is: `"`x`", ` just before the place. *)
let strings_passed ~file js =
  let opening = "\"" ^ file ^ ", line " in
  let found = ref [] in
  let rec scan from =
    match String.index_from_opt js from '"' with
    | None -> ()
    | Some at when at + String.length opening <= String.length js && String.sub js at (String.length opening) = opening -> (
      match String.index_from_opt js (at + 1) '"' with
      | None -> ()
      | Some close ->
        let literal = String.sub js at (close - at + 1) in
        (if is_place ~file literal then
           let before = if at >= 4 then String.sub js (at - 4) 4 else "" in
           let quoted =
             if before = "`\", " then
               match String.rindex_from_opt js (at - 4) '"' with
               | Some start when start < at - 4 && js.[start + 1] = '`' -> Some (String.sub js start (at - 2 - start))
               | _ -> None
             else None
           in
           found := (match quoted with Some quoted -> Quoted_and_place (quoted ^ ", " ^ literal) | None -> Place_alone literal) :: !found);
        scan (close + 1))
    | Some at -> scan (at + 1)
  in
  scan 0;
  List.sort_uniq compare !found

let passed_text = function Quoted_and_place text | Place_alone text -> text | Nothing_passed -> "nothing"

(* A program checked mode refused, by Strip_refusals' rule (the strip
   compare's): a later layer's (U6's or U7's), the middle's same refusal, or
   a difference. *)
let refused_verdict path (port : (Middle.Kava_program.read, Middle.Refusal.t) result) =
  let proved =
    match Strip_refusals.proved_outcome (Beyond_roc.as_held ~path (read (path ^ ".proved"))) with
    | Some proved -> proved
    | None ->
      Printf.printf "trap texts: %s.proved is no `kava-proved 1` oracle\n" path;
      exit 2
  in
  let middle = match port with Error (r : Middle.Refusal.t) -> Some (Printf.sprintf "kava: %s (line %d, column %d)\n" r.why r.position.line r.position.column) | Ok _ -> None in
  Strip_refusals.verdict ~strip:(Beyond_roc.as_held ~path (read (path ^ ".checked.refusal"))) ~proved ~middle

let checked_builds folder =
  let held = ref 0 and with_texts = ref 0 and no_text = ref 0 and checked_programs = ref 0 and later_layer = ref 0 and refused_alike = ref 0 and beyond = ref 0 and no_checked_build = ref 0 in
  List.iter
    (fun path ->
      let file = Filename.basename path in
      let checked = path ^ ".checked.js" in
      match (try Ok (Middle.Kava_program.read ~file (Corpus.read_source path)) with e -> Error (Printexc.to_string e)) with
      | Error why -> differ path ("the read broke: " ^ why)
      (* No checked output: a program edited since its seed, whose checked
         build was the Roc's and left with it (the port writes none yet). *)
      | Ok _ when not (Sys.file_exists checked) && not (Sys.file_exists (path ^ ".checked.refusal")) -> incr no_checked_build
      | Ok port when not (Sys.file_exists checked) -> (
        match refused_verdict path port with
        | Later_cost | Later_contracts -> incr later_layer
        | Matched _ -> incr refused_alike
        | Differs | Oracles_apart -> differ path ("checked mode refused it, and the port doesn't say so: " ^ String.trim (read (path ^ ".checked.refusal"))))
      | Ok (Error (refusal : Middle.Refusal.t)) when Beyond_roc.is_beyond ~path ~step:(Middle.Refusal.step_word refusal.rule) ~why:refusal.why -> incr beyond
      | Ok (Error (refusal : Middle.Refusal.t)) -> differ path ("the port refuses what checked mode built: " ^ refusal.why)
      | Ok (Ok program) ->
        incr checked_programs;
        let tokens = program.typed.ruled.owned.reader.tokens in
        let wanted = Long_lists.map (passed ~file tokens) program.program_traps in
        let found = strings_passed ~file (read checked) in
        List.iter
          (fun want ->
            match want with
            | Nothing_passed -> incr no_text
            | _ ->
              incr with_texts;
              if List.mem want found then incr held else differ path ("a trap's strings are not in its .checked.js: " ^ passed_text want))
          wanted;
        List.iter (fun got -> if not (List.mem got wanted) then differ path ("its .checked.js passes strings no trap gives: " ^ passed_text got)) found)
    (Corpus.programs folder ~marker:".proved");
  Printf.sprintf "trap texts: %d of %d traps' strings in %d programs' checked builds (%d traps print nothing); %d programs the port refuses alike; %d programs a later layer; %d refused beyond the Roc (Beyond_roc); %d with no checked build" !held !with_texts
    !checked_programs !no_text !refused_alike !later_layer !beyond !no_checked_build

(* Whether a printed line is one of [messages]. *)
let is_message line (messages : Middle.Trap_texts.messages) : bool =
  match messages with
  | Overflow_message text | Remainder_messages { zero = text } | Outside_message text | Missing_message text | Length_message text -> line = text
  | Division_messages { overflow; zero } -> line = overflow || line = zero
  | Power_messages { overflow; negative } -> line = overflow || line = negative
  | Conversion_message { before; after } ->
    String.length line > String.length before + String.length after && String.starts_with ~prefix:before line && String.ends_with ~suffix:after line
  | Silent -> false

(* kava's stops that are no trap of the census (Stop_texts, their one
   home): a stop of the heap, of Number's grammar or of a slice's cut, with
   no operation's place, so no trap's message is asked of it. *)
let is_stop line : bool =
  let unbroken text = if String.ends_with ~suffix:"\n" text then String.sub text 0 (String.length text - 1) else text in
  List.exists (fun text -> line = unbroken text) Stop_texts.[ out_of_memory; number_of_text; slice_inside_pair ]

let trap_runs folder =
  let runs = ref 0 and held = ref 0 in
  List.iter
    (fun path ->
      let run = path ^ ".wasm-run" in
      if Sys.file_exists run then
        let printed = List.filter (fun line -> String.starts_with ~prefix:"kava: " line && not (is_stop line)) (String.split_on_char '\n' (read run)) in
        if printed <> [] then begin
          incr runs;
          let file = Filename.basename path in
          match (try Ok (Middle.Kava_program.read ~file (Corpus.read_source path)) with e -> Error (Printexc.to_string e)) with
          | Error why -> differ path ("the read broke: " ^ why)
          | Ok (Error (refusal : Middle.Refusal.t)) -> differ path ("the port refuses a program whose run traps: " ^ refusal.why)
          | Ok (Ok program) ->
            let tokens = program.typed.ruled.owned.reader.tokens in
            let messages = Long_lists.map (Middle.Trap_texts.messages ~file tokens) program.program_traps in
            let unsaid = List.filter (fun line -> not (List.exists (is_message line) messages)) printed in
            if unsaid = [] then incr held else differ path ("its run prints no trap's message: " ^ String.concat " / " unsaid)
        end)
    (Corpus.programs folder ~marker:".wasm-run");
  Printf.sprintf "trap runs: %d of %d runs that trap print one of their traps' messages" !held !runs

(* The plants' trap lines, read without Trap_texts: each `kava: ` line a
   `.wasm-run` under oracles/wasm/extra prints is in the form the checked
   builds' helpers print, `kava: <i32|i64> <overflow|remainder by
   zero|division by zero>: `<op>` (<file>, line <l>, column <c>)` or
   `kava: <toI32|toI64> of <value> traps: no <i32|i64> holds it (<place>)`
   or `kava: item <read|stored> outside the array: `[]` (<place>)` or
   `kava: <get|take> of a key the Map doesn't hold: `<get|take>` (<place>)`, its
   file the plant's, and its quoted operation (or conversion, or an item's
   `[`) the source's own text at that line and column. So a plant's expected trap
   line is held by the program's text, not by the words the lowering
   emits. *)
(* Whether the `[` at line [l], column [c] (1-based) opens a store's
   target: past its matching `]`, on its line, comes `=` and not `==`. *)
let is_store_target (source_lines : string array) l c : bool =
  let row = source_lines.(l - 1) in
  let n = String.length row in
  let rec close i depth =
    if i >= n then None
    else
      match row.[i] with
      | '[' -> close (i + 1) (depth + 1)
      | ']' -> if depth = 1 then Some i else close (i + 1) (depth - 1)
      | _ -> close (i + 1) depth
  in
  match close (c - 1) 0 with
  | None -> false
  | Some j ->
      let rest = String.trim (String.sub row (j + 1) (n - j - 1)) in
      String.length rest >= 1 && rest.[0] = '=' && not (String.length rest >= 2 && rest.[1] = '=')

let plant_line_fault ~file ~source line =
  let fault why = Some (why ^ ": " ^ line) in
  let prefix = "kava: " in
  (* kava's stops (is_stop): not of an operation, so no place. *)
  if is_stop line then None
  else if not (String.starts_with ~prefix line && String.ends_with ~suffix:")" line) then fault "not `kava: ... (place)`"
  else
    match String.rindex_opt line '(' with
    | None -> fault "no place"
    | Some open_at -> (
        let place = String.sub line (open_at + 1) (String.length line - open_at - 2) in
        let head = String.sub line (String.length prefix) (open_at - String.length prefix - 1) in
        match (try Some (Scanf.sscanf place "%s@, line %d, column %d%!" (fun f l c -> (f, l, c))) with Scanf.Scan_failure _ | Failure _ | End_of_file -> None) with
        | None -> fault "a place not `<file>, line <l>, column <c>`"
        | Some (placed_file, l, c) ->
            let source_lines = Array.of_list (String.split_on_char '\n' source) in
            let at_place text =
              l >= 1 && l <= Array.length source_lines
              && (let row = source_lines.(l - 1) in
                  c >= 1 && c - 1 + String.length text <= String.length row && String.sub row (c - 1) (String.length text) = text)
            in
            if placed_file <> file then fault "another file's place"
            else
              let words = String.split_on_char ' ' head in
              match words with
              | [ ("toI32" | "toI64") as conversion; "of"; value; "traps:"; "no"; held; "holds"; "it" ] ->
                  if Float.of_string_opt value = None then fault "a value that is no number"
                  else if held <> (if conversion = "toI32" then "i32" else "i64") then fault "the wrong type for its conversion"
                  else if not (at_place conversion) then fault "its conversion isn't at its place"
                  else None
              | ("i32" | "i64") :: _ -> (
                  match String.index_opt head '`' with
                  | None -> fault "no quoted operation"
                  | Some tick ->
                      let said = String.sub head 4 (tick - 4) in
                      let quoted = String.sub head tick (String.length head - tick) in
                      let op = if String.length quoted >= 3 && quoted.[String.length quoted - 1] = '`' then String.sub quoted 1 (String.length quoted - 2) else "" in
                      if not (List.mem said [ "overflow: "; "remainder by zero: "; "division by zero: " ]) then fault "an unknown trap's words"
                      else if op = "" then fault "an empty quoted operation"
                      else if not (at_place op) then fault "its quoted operation isn't at its place"
                      else None)
              | [ "item"; ("read" | "stored" as access); "outside"; "the"; "array:"; "`[]`" ] ->
                  if not (at_place "[") then fault "its item's `[` isn't at its place"
                  else if is_store_target source_lines l c <> (access = "stored") then
                    fault (if access = "stored" then "its `[` is no store's target" else "its `[` is a store's target, not a read")
                  else None
              | [ ("get" | "take") as method_name; "of"; "a"; "key"; "the"; "Map"; "doesn't"; "hold:"; quoted ] ->
                  if quoted <> "`" ^ method_name ^ "`" then fault "a Map's trap quoting another method"
                  else if not (at_place method_name) then fault "its Map's method isn't at its place"
                  else None
              (* `new Array(n).fill(v)`'s length, quoting its `Array`. *)
              | [ "array"; "made"; "with"; "a"; "length"; "outside"; "0"; "to"; "2^32"; "-"; "1:"; "`Array`" ] ->
                  if not (at_place "Array") then fault "its `Array` isn't at its place" else None
              | _ -> fault "neither an integer's trap, a conversion's, an item's, a Map's nor an array's length")

let plant_traps folder =
  let plants = ref 0 and held = ref 0 in
  if Sys.file_exists folder then
    List.iter
      (fun path ->
        let run = path ^ ".wasm-run" in
        if Sys.file_exists run then
          let printed = List.filter (fun line -> String.starts_with ~prefix:"kava: " line && not (is_stop line)) (String.split_on_char '\n' (read run)) in
          if printed <> [] then begin
            incr plants;
            let faults = List.filter_map (plant_line_fault ~file:(Filename.basename path) ~source:(Corpus.read_source path)) printed in
            if faults = [] then incr held else differ path (String.concat " / " faults)
          end)
      (Corpus.programs folder ~marker:".wasm-run");
  Printf.sprintf "plant traps: %d of %d plants that trap print a line in kava's trap form, its operation the source's at its place" !held !plants

let () =
  match Sys.argv with
  | [| _; checked_folder; runs_folder |] ->
    let texts = checked_builds checked_folder in
    let runs = trap_runs runs_folder in
    let plants = plant_traps (Filename.concat (Filename.dirname runs_folder) "extra") in
    let differing = List.rev !differing in
    Printf.printf "%s; %d differ\n%s\n%s\n" texts (List.length differing) runs plants;
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> <oracles/wasm/programs>\n" Sys.argv.(0);
    exit 2
