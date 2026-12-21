let read path = In_channel.with_open_bin path In_channel.input_all

let differing = ref []
let differ path detail = differing := (path, detail) :: !differing

let is_message line (messages : Middle.Trap_texts.messages) : bool =
  match messages with
  | Overflow_message text | Remainder_messages { zero = text } | Outside_message text | Missing_message text | Length_message text | Narrowed_message text -> line = text
  | Division_messages { overflow; zero } -> line = overflow || line = zero
  | Power_messages { overflow; negative } -> line = overflow || line = negative
  | Conversion_message { before; after } ->
    String.length line > String.length before + String.length after && String.starts_with ~prefix:before line && String.ends_with ~suffix:after line
  | Silent -> false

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

let pin_line_fault ~file ~source line =
  let fault why = Some (why ^ ": " ^ line) in
  let prefix = "kava: " in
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
              | [ ("to_i32" | "to_i64") as conversion; "of"; value; "traps:"; "no"; held; "holds"; "it" ] ->
                  if Float.of_string_opt value = None then fault "a value that is no number"
                  else if held <> (if conversion = "to_i32" then "i32" else "i64") then fault "the wrong type for its conversion"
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
              | [ "item"; "read"; "outside"; "the"; "string:"; quoted ] -> (
                  let op = if String.length quoted >= 3 then String.sub quoted 1 (String.length quoted - 2) else "" in
                  let is_stopped name : bool =
                    match Middle.Builtin_table.text_method_named name with
                    | Some m -> List.mem Middle.Builtin_table.Outside_the_string (Middle.Builtin_table.text_facts m).stops
                    | None -> false
                  in
                  match op with
                  | "[]" -> if not (at_place "[") then fault "its string's `[` isn't at its place" else None
                  | name when is_stopped name -> if not (at_place name) then fault "its string's method isn't at its place" else None
                  | _ -> fault "a string's read quoting no method that reads outside a string")
              | [ ("get" | "take") as method_name; "of"; "a"; "key"; "the"; "Map"; "doesn't"; "hold:"; quoted ] ->
                  if quoted <> "`" ^ method_name ^ "`" then fault "a Map's trap quoting another method"
                  else if not (at_place method_name) then fault "its Map's method isn't at its place"
                  else None
              | [ "array"; "made"; "with"; "a"; "length"; "outside"; "0"; "to"; "2^32"; "-"; "1:"; "`Array`" ] ->
                  if not (at_place "Array") then fault "its `Array` isn't at its place" else None
              | _ -> fault "neither an integer's trap, a conversion's, an item's, a string's read, a Map's nor an array's length")

let pin_traps folder =
  let pins = ref 0 and held = ref 0 in
  if Sys.file_exists folder then
    List.iter
      (fun path ->
        let run = path ^ ".wasm-run" in
        if Sys.file_exists run then
          let printed = List.filter (fun line -> String.starts_with ~prefix:"kava: " line && not (is_stop line)) (String.split_on_char '\n' (read run)) in
          if printed <> [] then begin
            incr pins;
            let faults = List.filter_map (pin_line_fault ~file:(Filename.basename path) ~source:(Corpus.read_source path)) printed in
            if faults = [] then incr held else differ path (String.concat " / " faults)
          end)
      (Corpus.programs folder ~marker:".wasm-run");
  Printf.sprintf "pin traps: %d of %d pins that trap print a line in kava's trap form, its operation the source's at its place" !held !pins

let () =
  match Sys.argv with
  | [| _; runs_folder |] ->
    let runs = trap_runs runs_folder in
    let pins = pin_traps runs_folder in
    let differing = List.rev !differing in
    Printf.printf "%s; %d differ\n%s\n" runs (List.length differing) pins;
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/wasm/programs>\n" Sys.argv.(0);
    exit 2
