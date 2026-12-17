(* Hand-written. The port's text of each derived oracle file, the one home
   of the printers the compares hold to the oracles and commands/oracle_print
   prints: each function gives exactly the bytes the port's file of that
   kind holds. The compares (checks/compare_*.ml) add only what is theirs:
   catching a run that breaks, counting, the census. Printers that live in
   a module of their own are named here as well: the resolved tree
   (Ast_lines.resolved_lines), the reader's facts (Reader_lines), what
   typing proved (Proved_lines) and the bytecode's places
   (Bytecode_places). *)

(* `<input>.tree`: kava's tree mode, the resolved tree or the first fault. *)
let tree text = Ast_lines.resolved_lines text

(* `<program>.reader`: the `kava-reader 1` oracle. *)
let reader ~file text = Reader_lines.lines ~file text

(* `<program>.found`, the `kava-found 1` format (docs/MIDDLE.md, section 3):
   a refusal up to the ownership rules, or their Found. *)
let found_refusal_lines (refusal : Middle.Refusal.t) =
  Printf.sprintf "kava-found 1\nrefused\t%s\t%d\t%d\t%s\n" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column
    refusal.why

let place_lines ~heading ~item (places : Lexer.source_position list) =
  let numbered = Long_lists.mapi (fun i (p : Lexer.source_position) -> Printf.sprintf "%s\t%d\t%d\t%d\n" item i p.line p.column) places in
  Printf.sprintf "%s\t%d\n%s" heading (List.length places) (String.concat "" numbered)

(* FoundLines.roc's found_lines. An append's form is the Roc's: `PlusAssign`
   for `s += e`, whose name and operator share the target's place, and
   `Plus` for `s = s + e` (Middle.Ownership_facts.append says why). *)
let found_lines (found : Middle.Ownership_facts.found) =
  let append i (a : Middle.Ownership_facts.append) =
    let form = if a.name.line = a.operator.line && a.name.column = a.operator.column then "PlusAssign" else "Plus" in
    Printf.sprintf "append\t%d\t%d\t%d\t%d\t%d\t%s\n" i a.name.line a.name.column a.operator.line a.operator.column form
  in
  String.concat ""
    [ "kava-found 1\n";
      place_lines ~heading:"moves" ~item:"move" found.moves;
      Printf.sprintf "appends\t%d\n" (List.length found.appends);
      String.concat "" (Long_lists.mapi append found.appends);
      place_lines ~heading:"takes" ~item:"take" (Long_lists.map (fun (t : Middle.Ownership_facts.take) -> t.dot) found.takes);
      place_lines ~heading:"take-calls" ~item:"take-call" (Long_lists.map (fun (t : Middle.Ownership_facts.take) -> t.call) found.takes) ]

(* The `.found` text of Kava_program.owned's outcome. *)
let found_of_owned (owned : (Middle.Kava_program.owned, Middle.Refusal.t) result) =
  match owned with Error refusal -> found_refusal_lines refusal | Ok owned -> found_lines owned.found

let found ~file text = found_of_owned (Middle.Kava_program.owned ~file text)

(* `<program>.proved`, the `kava-proved 1` format: the refusal line (no
   line break), or what typing proved (Proved_lines). *)
type proved = Proved_refused of string | Proved_read of string

let proved_refusal_line (refusal : Middle.Refusal.t) =
  Printf.sprintf "refused\t%s\t%d\t%d\t%s" (Middle.Refusal.step_word refusal.rule) refusal.position.line refusal.position.column refusal.why

(* What typing proved of a program read: the lines after the header. *)
let proved_lines (read : Middle.Kava_program.read) =
  let typed = read.typed in
  let reader = typed.ruled.owned.reader in
  let declared_fields =
    if typed.ruled.is_judged then
      Long_lists.map (fun (field : Middle.Reader_facts.typed_field) -> (Middle.Tokens.get reader.tokens field.name_index).position) reader.typed_fields
    else []
  in
  Proved_lines.lines ~is_judged:typed.ruled.is_judged ~declared_fields typed.proved

let proved_of_read (read : (Middle.Kava_program.read, Middle.Refusal.t) result) =
  match read with Error refusal -> Proved_refused (proved_refusal_line refusal) | Ok read -> Proved_read (proved_lines read)

let proved_text = function Proved_refused line -> "kava-proved 1\n" ^ line ^ "\n" | Proved_read lines -> "kava-proved 1\n" ^ lines

let proved ~file text = proved_text (proved_of_read (Middle.Kava_program.read ~file text))

(* kava's strip mode: `<program>.strip.js`, its text, or
   `<program>.strip.refusal`, kava's refusal line (Kava.roc). *)
type strip = Strip_text of string | Strip_refused of string

let strip_refusal_line (refusal : Middle.Refusal.t) = Printf.sprintf "kava: %s (line %d, column %d)\n" refusal.why refusal.position.line refusal.position.column

let strip ~file text =
  match Middle.Kava_program.typed ~file text with
  | Error refusal -> Strip_refused (strip_refusal_line refusal)
  | Ok typed -> Strip_text (Middle.Kava_output.strip typed)

(* `<input>.places` (the core library) and `<input>.canvas-places` (the
   canvas library): the bytecode's places then `[exit 0]`, or the refusal
   then `[exit 1]`; the refresh writes the file only for an input that
   compiles. *)
let places_outcome library text = Bytecode_places.program_places text library

let places_text (outcome : (string, string) result) =
  match outcome with Ok printed -> printed ^ "[exit 0]\n" | Error refusal -> refusal ^ "[exit 1]\n"

(* The canvas modules, from oracles/wasm/MANIFEST's `canvas-module <name>
   <input> <manifest> <file> <exports> run|boundary <keep>` rows: each one's
   name, its input's path (under [oracles]/programs), its exports and its
   keep set (the exports its page calls in the frame whose memory it
   keeps; Lower_exports' contract). *)
type canvas = { canvas_name : string; input : string; canvas_exports : string list; canvas_keep : string list }

let canvas_modules oracles =
  List.filter_map
    (fun line ->
      match String.split_on_char '\t' line with
      | [ "canvas-module"; canvas_name; input; _; _; exports; _; keep ] ->
          let names text = if text = "-" then [] else String.split_on_char ',' text in
          Some { canvas_name; input = Filename.concat (Filename.concat oracles "programs") input; canvas_exports = names exports; canvas_keep = names keep }
      | _ -> None)
    (String.split_on_char '\n' (In_channel.with_open_bin (Filename.concat oracles "MANIFEST") In_channel.input_all))

let type_name (t : Wasm_backend.Value_type.t) = match t with I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64"

(* `<input>.wasm-exports`, a canvas module's: its export section, one
   export a line, a function with its type, a global with its type and
   mutability. *)
let export_lines (m : Wasm_backend.Wasm_module.t) =
  let types = Array.of_list m.types and imports = Array.of_list m.function_imports in
  let codes = Array.of_list m.codes and globals = Array.of_list m.globals in
  let listed ts = String.concat " " (Long_lists.map type_name ts) in
  String.concat ""
    (Long_lists.map
       (fun (e : Wasm_backend.Wasm_module.export) ->
         match e.target with
         | Function index ->
             let index = (index :> int) in
             let type_index =
               if index < Array.length imports then imports.(index).type_index
               else codes.(index - Array.length imports).code_type_index
             in
             let t = types.((type_index :> int)) in
             Printf.sprintf "%s func (%s) -> (%s)\n" e.export_name (listed t.parameters) (listed t.results)
         | Memory _ -> e.export_name ^ " memory\n"
         | Global index ->
             let g = globals.((index :> int)) in
             let value_type = match g.initial_value with Initial_i32 _ -> "i32" | Initial_i64 _ -> "i64" | Initial_f64 _ -> "f64" in
             Printf.sprintf "%s global %s %s\n" e.export_name value_type (match g.mutability with Mutable -> "var" | Constant -> "const"))
       m.exports)

(* kava's blanked mode, the front end's texts of a middle program
   (oracles/front_end/inputs/<program>.ExpectsAsCode.js and
   `.ExpectsCut.js`): the reader's refusal, or the text with each `expect`
   kept as code and, when it differs, the text with each cut. The front
   end's MANIFEST lists a refused program (kava's blanked mode refuses at
   later steps too) and a program with one text, so neither is a file. *)
type blanked = Blanked_refused of string | Blanked_texts of { as_code : string; cut : string option }

let blanked ~file text =
  match Middle.Kava_reader.read ~file text with
  | Error (refusal : Middle.Refusal.t) -> Blanked_refused refusal.why
  | Ok reader ->
    let as_code = Middle.Ownership.blanked_text reader Expects_as_code and cut = Middle.Ownership.blanked_text reader Expects_cut in
    Blanked_texts { as_code; cut = (if cut = as_code then None else Some cut) }
