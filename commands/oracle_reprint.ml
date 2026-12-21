(* oracle_reprint: every oracle file the port prints, printed again in one
   process. A file whose bytes moved is written, a file the port no longer
   writes is deleted, and each is named on stdout. What moved is read in
   git's diff, and the commit says why (oracles/README.md). *)

let fail_with code message =
  prerr_endline ("oracle_reprint: " ^ message);
  exit code

let read path = In_channel.with_open_bin path In_channel.input_all

type layer = { name : string; folder : string; markers : string list; program_suffix : string; printed : string list }

let front_end = { name = "front_end"; folder = "oracles/front_end/inputs/"; markers = [ ".tree" ]; program_suffix = ".js"; printed = [ ".tree" ] }

let middle =
  { name = "middle"; folder = "oracles/middle/programs/"; markers = [ ".proved" ]; program_suffix = "";
    printed = [ ".reader"; ".found"; ".proved"; ".strip.js"; ".strip.refusal"; ".ExpectsAsCode.js"; ".ExpectsCut.js"; ".ExpectsAsCode.js.tree"; ".ExpectsCut.js.tree" ] }

let vm = { name = "vm"; folder = "oracles/vm/programs/"; markers = [ ".out"; ".log" ]; program_suffix = ""; printed = [ ".places"; ".canvas-places" ] }

let wasm = { name = "wasm"; folder = "oracles/wasm/programs/"; markers = [ ".wasm-run"; ".wasm-exports" ]; program_suffix = ".kava"; printed = [ ".wasm-exports" ] }

let layers = [ front_end; middle; vm; wasm ]

let front_end_kinds = [ ".ExpectsAsCode.js"; ".ExpectsCut.js"; ".ExpectsAsCode.js.tree"; ".ExpectsCut.js.tree" ]

let middle_folder = middle.folder

(* A front-end input that is a middle program's text is printed by the
   middle, as its program's kind. *)
let programs layer =
  List.sort_uniq compare
    (List.concat_map (fun marker -> Corpus.programs (Filename.chop_suffix layer.folder "/") ~marker) layer.markers)
  |> List.filter (fun path ->
         Filename.check_suffix path layer.program_suffix && not (List.exists (Filename.check_suffix path) [ ".ExpectsAsCode.js"; ".ExpectsCut.js" ]))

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
    | None -> Some "later unproved"
    | Some proved -> (
      match Strip_refusals.later_by_oracles ~strip:(read refusal_at) ~proved with
      | Some Later_cost -> Some "later cost"
      | Some Later_contracts -> Some "later contracts"
      | Some (Matched _ | Differs | Oracles_apart) | None -> None)

let () =
  match Sys.argv with
  | [| _ |] ->
    let started = Unix.gettimeofday () in
    let written = ref 0 and deleted = ref 0 and files = ref 0 and count = ref 0 in
    List.iter
      (fun layer ->
        List.iter
          (fun path ->
            incr count;
            if later_layer layer path = None then
              List.iter
                (fun kind ->
                  if not (List.mem kind front_end_kinds && not (has_front_end_texts path)) then begin
                    let at = target kind path in
                    let bytes = try printed layer kind path with e -> fail_with 3 (path ^ ": the port broke: " ^ Printexc.to_string e) in
                    match bytes with
                    | Some bytes ->
                      incr files;
                      if not (Sys.file_exists at) || read at <> bytes then begin
                        Out_channel.with_open_bin at (fun oc -> Out_channel.output_string oc bytes);
                        incr written;
                        print_endline ("wrote " ^ at)
                      end
                    | None ->
                      if Sys.file_exists at then begin
                        Sys.remove at;
                        incr deleted;
                        print_endline ("deleted " ^ at)
                      end
                  end)
                layer.printed)
          (programs layer))
      layers;
    Printf.printf "oracle_reprint: %d programs, %d files printed; %d written, %d deleted (%.1f s)\n" !count !files !written !deleted (Unix.gettimeofday () -. started)
  | _ -> fail_with 2 "usage: oracle_reprint (from the repository's root)"
