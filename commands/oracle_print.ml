let fail_with code message =
  prerr_endline ("oracle_print: " ^ message);
  exit code

let read path = In_channel.with_open_bin path In_channel.input_all

type layer = { name : string; folders : string list; program_suffix : string; printed : string list; unprinted : (string * string) list }

let front_end = { name = "front_end"; folders = [ "oracles/front_end/inputs/" ]; program_suffix = ".js"; printed = [ ".tree" ]; unprinted = [] }

let middle =
  { name = "middle"; folders = [ "oracles/middle/programs/" ]; program_suffix = "";
    printed = [ ".reader"; ".found"; ".proved"; ".strip.js"; ".strip.refusal"; ".ExpectsAsCode.js"; ".ExpectsCut.js"; ".ExpectsAsCode.js.tree"; ".ExpectsCut.js.tree" ];
    unprinted =
      [ (".checked.js", "the port has no checked mode yet (middle/kava_output.mli: strip mode only)");
        (".checked.refusal", "the port has no checked mode yet (middle/kava_output.mli: strip mode only)") ] }

let vm =
  { name = "vm"; folders = [ "oracles/vm/programs/" ]; program_suffix = ""; printed = [ ".places"; ".canvas-places" ];
    unprinted =
      [ (".out", "js-vm's run, compared in checks/compare_vm.ml, which the browser build shares; not yet in checks/oracle_texts.ml");
        (".counts", "js-vm's run, compared in checks/compare_vm.ml, which the browser build shares; not yet in checks/oracle_texts.ml");
        (".every.counts", "js-vm's run, compared in checks/compare_vm.ml, which the browser build shares; not yet in checks/oracle_texts.ml");
        (".log", "js-canvas's run, compared in checks/compare_vm.ml, which the browser build shares; not yet in checks/oracle_texts.ml") ] }

let wasm =
  { name = "wasm"; folders = [ "oracles/wasm/programs/"; "oracles/wasm/extra/" ]; program_suffix = ".kava"; printed = [ ".wasm-exports" ];
    unprinted =
      [ (".wasm-run", "node's run of the program (the strip, for an extra plant; oracles/README.md), not the port's");
        (".wasm-counted", "our module's count of instructions run, a golden held exactly (checks/wasm_counted.mjs); edited by hand from the compare's DIFFER line");
        (".wasm-refusal", "the Roc's refusal, whose words are not ours; the port's outcome is a line of oracles/wasm/refusals.txt") ] }

let layer_kinds layer = Long_lists.append layer.printed (Long_lists.map fst layer.unprinted)

let layers = [ front_end; middle; vm; wasm ]

let accepted_paths =
  "a program under oracles/ by its outputs' stem (its source is test_programs/'s), given from the repository's root: oracles/front_end/inputs/**.js (its .tree's stem), oracles/middle/programs/** (a .kava or .js program, its .proved there), an input under oracles/vm/programs/ (the stem of its .out or .log), or oracles/wasm/programs/**.kava or oracles/wasm/extra/**.kava"

let is_program_stem path : bool =
  if String.starts_with ~prefix:"oracles/middle/programs/" path then Sys.file_exists (path ^ ".proved")
  else if String.starts_with ~prefix:"oracles/wasm/" path then List.exists (fun suffix -> Sys.file_exists (path ^ suffix)) [ ".wasm-run"; ".wasm-refusal"; ".wasm-exports" ]
  else if String.starts_with ~prefix:"oracles/front_end/inputs/" path then Sys.file_exists (path ^ ".tree")
  else if String.starts_with ~prefix:"oracles/vm/programs/" path then Sys.file_exists (path ^ ".out") || Sys.file_exists (path ^ ".log")
  else false

let program_layer path =
  let parts = String.split_on_char '/' path in
  if Filename.is_relative path = false || List.mem ".." parts || List.mem "." parts || List.mem "" parts then None
  else if not (is_program_stem path) then None
  else
    List.find_opt
      (fun l ->
        not (List.exists (fun suffix -> Filename.check_suffix path suffix) (layer_kinds l))
        && List.exists (fun folder -> String.starts_with ~prefix:folder path) l.folders
        && Filename.check_suffix path l.program_suffix
        && (l.name <> "vm" || Sys.file_exists (path ^ ".out") || Sys.file_exists (path ^ ".log")))
      layers

let front_end_kinds = [ ".ExpectsAsCode.js"; ".ExpectsCut.js"; ".ExpectsAsCode.js.tree"; ".ExpectsCut.js.tree" ]

let middle_folder = "oracles/middle/programs/"

let target kind path =
  if List.mem kind front_end_kinds then
    "oracles/front_end/inputs/" ^ String.sub path (String.length middle_folder) (String.length path - String.length middle_folder) ^ kind
  else path ^ kind

let has_front_end_texts path : bool = Sys.file_exists (target ".ExpectsAsCode.js" path)

let rec printed layer kind path =
  let file = Filename.basename path in
  let text = Corpus.read_source path in
  match (layer.name, kind) with
  | "front_end", ".tree" -> Some (Oracle_texts.tree text)
  | "middle", ".reader" -> Some (Oracle_texts.reader ~file text)
  | "middle", ".found" -> Some (Oracle_texts.found ~file text)
  | "middle", ".proved" -> Some (Oracle_texts.proved ~file text)
  | "middle", ".strip.js" -> ( match Oracle_texts.strip ~file text with Strip_text js -> Some js | Strip_refused _ -> None)
  | "middle", ".strip.refusal" -> ( match Oracle_texts.strip ~file text with Strip_refused line -> Some line | Strip_text _ -> None)
  | "middle", (".ExpectsAsCode.js" | ".ExpectsCut.js") -> (
    if not (has_front_end_texts path) then None
    else
      match Oracle_texts.blanked ~file text with
      | Blanked_refused _ -> None
      | Blanked_texts { as_code; cut } -> if kind = ".ExpectsAsCode.js" then Some as_code else cut)
  | "middle", (".ExpectsAsCode.js.tree" | ".ExpectsCut.js.tree") ->
    Option.map Oracle_texts.tree (printed layer (Filename.chop_suffix kind ".tree") path)
  | "vm", (".places" | ".canvas-places") ->
    let is_canvas : bool = Sys.file_exists (path ^ ".log") in
    if is_canvas <> (kind = ".canvas-places") then None
    else (
      match Oracle_texts.places_outcome (if is_canvas then Ast.Canvas else Ast.Core) text with
      | Ok _ as compiled -> Some (Oracle_texts.places_text compiled)
      | Error _ -> None)
  | "wasm", ".wasm-exports" -> (
    match List.find_opt (fun (c : Oracle_texts.canvas) -> c.input = path) (Oracle_texts.canvas_modules "oracles/wasm") with
    | None -> None
    | Some c -> (
      match Wasm_lowering.Program_module.compiled ~file ~exports:c.canvas_exports ~keep:c.canvas_keep ~free_body:Listing text with
      | Compiled compiled -> Some (Oracle_texts.export_lines compiled.wasm)
      | Kava_refused why -> fail_with 3 (path ^ ": a canvas module kava refuses: " ^ why)
      | Lowering_refused refusal -> fail_with 3 (path ^ ": a canvas module not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)))
  | _ -> fail_with 2 (Printf.sprintf "kava's bug: the %s layer names %s, which no printer here prints" layer.name kind)

let later_layer layer path =
  let refusal_at = path ^ ".strip.refusal" and proved_at = path ^ ".proved" in
  if layer.name <> "middle" || not (Sys.file_exists refusal_at) then None
  else
    match if Sys.file_exists proved_at then Strip_refusals.proved_outcome (read proved_at) else None with
    | None -> Some "later unjudged"
    | Some proved -> (
      match Strip_refusals.later_by_oracles ~strip:(read refusal_at) ~proved with
      | Some Later_cost -> Some "later cost"
      | Some Later_contracts -> Some "later contracts"
      | Some (Matched _ | Differs | Oracles_apart) | None -> None)

let guarded f = try f () with e -> fail_with 3 ("the port broke: " ^ Printexc.to_string e)

let () =
  match Sys.argv with
  | [| _; kind; path |] -> (
    let layer = match program_layer path with Some l -> l | None -> fail_with 2 (Printf.sprintf "%s is not %s" path accepted_paths) in
    let kinds = layer_kinds layer in
    match kind with
    | "files" ->
      let lines =
        guarded (fun () ->
            Long_lists.append (Option.to_list (later_layer layer path))
            @@ Long_lists.append
                 (List.filter_map
              (fun k ->
                if List.mem k front_end_kinds && not (has_front_end_texts path) then None
                else Some ((match printed layer k path with Some _ -> "write " | None -> "none ") ^ k ^ " " ^ target k path))
              layer.printed)
                 (Long_lists.map (fun (k, _) -> "unprinted " ^ k ^ " " ^ target k path) layer.unprinted))
      in
      List.iter print_endline lines
    | _ when List.mem_assoc kind layer.unprinted ->
      fail_with 2 (Printf.sprintf "%s has no port printer: %s" kind (List.assoc kind layer.unprinted))
    | _ when List.mem kind layer.printed -> (
      match guarded (fun () -> printed layer kind path) with
      | Some bytes -> print_string bytes
      | None -> fail_with 1 (Printf.sprintf "the port writes no %s for %s" kind path))
    | _ ->
      fail_with 2 (Printf.sprintf "%s is no kind of the %s layer; it takes files, %s" kind layer.name (String.concat ", " kinds)))
  | _ -> fail_with 2 "usage: oracle_print <kind> <program path>, or oracle_print files <program path>"
