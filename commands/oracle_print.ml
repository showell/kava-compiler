(* oracle_print: the port's text of one derived oracle file of a program
   under oracles/, printed by checks/oracle_texts.ml, the printers the
   compares hold the oracles to. Run from the repository's root:

     oracle_print <kind> <program path>
     oracle_print files <program path>

   <kind> is the oracle file's suffix (the file is `<program path><kind>`):
   `.tree` for a front-end input (oracles/front_end/inputs/**.js); `.reader`,
   `.found`, `.proved`, `.strip.js` and `.strip.refusal` for a middle program
   (oracles/middle/programs/**.kava); `.places` and `.canvas-places` for a
   VM input (oracles/vm/programs/, a file with its `.out` or `.log` beside
   it); `.wasm-exports` for a wasm program (oracles/wasm/programs/**.kava,
   oracles/wasm/extra/**.kava). It prints exactly the bytes the port's file
   holds and exits 0; or, when the port writes no file of that kind for the
   program (a strip refusal has no `.strip.js`, an input that doesn't
   compile no `.places`, a module no page calls no `.wasm-exports`), says so
   on stderr and exits 1.

   `files` lists the program's layer's kinds, one a line: `write <kind>`
   for a file the port writes, `none <kind>` for a kind it prints but
   writes no file of for this program, and `unprinted <kind>` for a kind
   that has no port printer (the Roc's, node's or a run's output), which
   this command refuses.

   A path that is not a program under oracles/, an unknown kind or an
   unprinted one is refused, naming what it accepts, with exit 2; a port
   that breaks (an exception) exits 3. *)

let fail_with code message =
  prerr_endline ("oracle_print: " ^ message);
  exit code

let read path = In_channel.with_open_bin path In_channel.input_all

(* A layer: the folders its programs are under, the program's own suffix,
   the kinds the port prints and those it has no printer for, each with
   why. *)
type layer = { name : string; folders : string list; program_suffix : string; printed : string list; unprinted : (string * string) list }

let front_end = { name = "front_end"; folders = [ "oracles/front_end/inputs/" ]; program_suffix = ".js"; printed = [ ".tree" ]; unprinted = [] }

let middle =
  { name = "middle"; folders = [ "oracles/middle/programs/" ]; program_suffix = ".kava";
    printed = [ ".reader"; ".found"; ".proved"; ".strip.js"; ".strip.refusal" ];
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
        (".wasm-counted", "a baseline, never regenerated: the Roc module's count and pages (scripts/refresh_wasm_oracles.shale), which the port's are held at or below");
        (".wasm-refusal", "the Roc's refusal, whose words are not ours; the port's outcome is a line of oracles/wasm/refusals.txt") ] }

let layers = [ front_end; middle; vm; wasm ]

let accepted_paths =
  "a program under oracles/, given from the repository's root: oracles/front_end/inputs/**.js, oracles/middle/programs/**.kava, an input under oracles/vm/programs/ (its .out or .log beside it), or oracles/wasm/programs/**.kava or oracles/wasm/extra/**.kava"

let layer_of path =
  let parts = String.split_on_char '/' path in
  if Filename.is_relative path = false || List.mem ".." parts || List.mem "." parts || List.mem "" parts then None
  else if not (Sys.file_exists path) || Sys.is_directory path then None
  else
    (* A path that is one of its layer's oracle files is no program; the
       VM's `<name>.kava.strip.js` inputs end in a middle kind and are. *)
    List.find_opt
      (fun l ->
        not (List.exists (fun suffix -> Filename.check_suffix path suffix) (l.printed @ List.map fst l.unprinted))
        && List.exists (fun folder -> String.starts_with ~prefix:folder path) l.folders
        && Filename.check_suffix path l.program_suffix
        && (l.name <> "vm" || Sys.file_exists (path ^ ".out") || Sys.file_exists (path ^ ".log")))
      layers

(* The port's file of [kind] for the program at [path] of [layer]: Some
   bytes, or None when it writes none. *)
let printed layer kind path =
  let file = Filename.basename path in
  let text = read path in
  match (layer.name, kind) with
  | "front_end", ".tree" -> Some (Oracle_texts.tree text)
  | "middle", ".reader" -> Some (Oracle_texts.reader ~file text)
  | "middle", ".found" -> Some (Oracle_texts.found ~file text)
  | "middle", ".proved" -> Some (Oracle_texts.proved ~file text)
  | "middle", ".strip.js" -> ( match Oracle_texts.strip ~file text with Strip_text js -> Some js | Strip_refused _ -> None)
  | "middle", ".strip.refusal" -> ( match Oracle_texts.strip ~file text with Strip_refused line -> Some line | Strip_text _ -> None)
  | "vm", (".places" | ".canvas-places") ->
    (* A canvas input (its `.log` beside it) is placed on the canvas
       library, a console input on the core one. *)
    let is_canvas = Sys.file_exists (path ^ ".log") in
    if is_canvas <> (kind = ".canvas-places") then None
    else (
      match Oracle_texts.places_outcome (if is_canvas then Ast.Canvas else Ast.Core) text with
      | Ok _ as compiled -> Some (Oracle_texts.places_text compiled)
      | Error _ -> None)
  | "wasm", ".wasm-exports" -> (
    match List.find_opt (fun (c : Oracle_texts.canvas) -> c.input = path) (Oracle_texts.canvas_modules "oracles/wasm") with
    | None -> None
    | Some c -> (
      match Wasm_lowering.Program_module.compiled ~file ~exports:c.canvas_exports ~free_body:Listing text with
      | Compiled compiled -> Some (Oracle_texts.export_lines compiled.wasm)
      | Kava_refused why -> fail_with 3 (path ^ ": a canvas module kava refuses: " ^ why)
      | Lowering_refused refusal -> fail_with 3 (path ^ ": a canvas module not compiled: " ^ Wasm_lowering.Lower_refusals.text refusal)))
  | _ -> fail_with 2 (Printf.sprintf "kava's bug: the %s layer names %s, which no printer here prints" layer.name kind)

let guarded f = try f () with e -> fail_with 3 ("the port broke: " ^ Printexc.to_string e)

let () =
  match Sys.argv with
  | [| _; kind; path |] -> (
    let layer = match layer_of path with Some l -> l | None -> fail_with 2 (Printf.sprintf "%s is not %s" path accepted_paths) in
    let kinds = layer.printed @ List.map fst layer.unprinted in
    match kind with
    | "files" ->
      let lines =
        guarded (fun () ->
            List.map (fun k -> (match printed layer k path with Some _ -> "write " | None -> "none ") ^ k) layer.printed
            @ List.map (fun (k, _) -> "unprinted " ^ k) layer.unprinted)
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
