(* Hand-written, not generated. The bodies of the two VM commands, js-vm
   and js-canvas (roc-js-interpreter's js/roc/JsVm.roc and JsCanvas.roc),
   over the VM (vm/vm.ml): what each prints, line by
   line, handed to [out] as the Roc's `echo!` prints it, and the exit code
   it ends with. commands/js_vm.ml and commands/js_canvas.ml are the commands;
   checks/compare_vm.ml runs these against oracles/vm (docs/VM.md, lane 5).

   Both are ported whole: every option, argument and host function the Roc
   apps have. What the Roc crashes on (a canvas builtin under js-vm, which
   runs on the core library) raises Roc.Crash.Crash with the Roc's own
   message. *)

(* js-vm's options (JsVm.roc's `Options`): the counts line printed
   (`--counts`) or left out. *)
type counts_line = Printed | Left_out

type js_vm_options = { collecting : Vm.settings_collecting; counts_line : counts_line }

(* The options [words] name, or the first word that is none
   (JsVm.roc's options_of). *)
let js_vm_options words =
  List.fold_left
    (fun so_far word ->
      match (so_far, word) with
      | Ok options, "--collect-at-every-allocation" -> Ok { options with collecting = Vm.Every_allocation }
      | Ok options, "--counts" -> Ok { options with counts_line = Printed }
      | Ok _, _ -> Error word
      | (Error _ as unknown), _ -> unknown)
    (Ok { collecting = Vm.Doubling; counts_line = Left_out })
    words

let js_vm_usage = "usage: js-vm \"<program>\" [--collect-at-every-allocation] [--counts]\n"
let js_canvas_usage = "usage: js-canvas <frames> \"<program>\" [<keys>] [<clicks>]\n"

(* The line a parser fault ends a run with (JsVm.roc and JsCanvas.roc). *)
let fault_line (fault : Lexer.fault) =
  Printf.sprintf "js: %s (line %d, column %d)\n" fault.why fault.position.line fault.position.column

(* The program [src] compiled on [library], or the line its refusal ends a
   run with. *)
let compiled src library =
  match Front_end.resolved_program src library with
  | Ok resolved -> (
    match Compile.program resolved.tree with
    | Ok program -> Ok program
    | Error (Compile.Unsupported why) -> Error ("js: " ^ why ^ "\n"))
  | Error fault -> Error (fault_line fault)

(* js-vm's host (JsVm.roc's command_host): it prints each log line; the
   core library has nothing else to call it with, so anything else is the
   Roc's crash. *)
let command_host out : Canvas.host =
  {
    emit = (function Canvas.Log line -> out (line ^ "\n") | _ -> Roc.Crash.crash "js-vm: the core library has no canvas builtin");
    pointer = (fun _ -> Roc.Crash.crash "js-vm: the core library has no mouseX or mouseY");
    key = (fun _ -> Roc.Crash.crash "js-vm: the core library has no keyIsDown");
    collected = (fun _ -> ());
  }

(* js-vm's effects budget: a console program's effects are its console
   lines, so this is the most lines a run may print. JsVm.roc's is 10^12,
   past any run; steps do not bound it, since they are counted only at loop
   back-edges and closure entries (`arr.forEach(console.log)` prints n lines
   in about one step). 10^9 is under 2^30, so an int holds it under
   wasm_of_ocaml's 31 bits and js_of_ocaml's 32 too. *)
let console_line_limit = 1_000_000_000

(* js-vm on [src] (JsVm.roc's run_program!): its exit code. *)
let js_vm ~out src options =
  match compiled src Ast.Core with
  | Error line ->
    out line;
    1
  | Ok program -> (
    let outcome =
      Vm.run_effect (command_host out) program
        { library = Ast.Core; steps = 200000000; effects = console_line_limit; collecting = options.collecting }
    in
    (match options.counts_line with
     | Printed ->
       out (Printf.sprintf "js-vm start-up: cells %d live %d\n" outcome.start_up_cells outcome.start_up_live);
       out (Printf.sprintf "js-vm: steps %d cells %d live %d collections %d\n" outcome.steps outcome.program_cells outcome.program_live outcome.collections)
     | Left_out -> ());
    match outcome.ending with
    | Vm.Finished -> 0
    | Vm.Faulted why ->
      out ("js: " ^ why ^ "\n");
      1
    | Vm.Uncaught line ->
      out (line ^ "\n");
      1)

(* A click js-canvas is given: before which frame, and where. *)
type click = { frame : int; x : float; y : float }

(* A frame count or a click's frame, read by U64.from_str as the Roc reads
   it (roc_builtins/u64.ml: `+2` and `1_0` too; an exponent or radix form, or one
   past 63 bits, the port refuses with a crash, where Roc answers). *)
let whole_number text = match Roc.U64.from_str text with Ok n -> Some n | Error _ -> None

(* The clicks `<frame>:<x>:<y>,...` names, or none when any is malformed
   (JsCanvas.roc's clicks_of); F64.from_str reads x and y, as the Roc does. *)
let parsed_clicks text =
  if text = "" then Some []
  else
    let click each =
      match String.split_on_char ':' each with
      | [ frame_text; x_text; y_text ] -> (
        match (whole_number frame_text, Roc.F64.from_str x_text, Roc.F64.from_str y_text) with
        | Some frame, Ok x, Ok y -> Some { frame; x; y }
        | _ -> None)
      | _ -> None
    in
    let clicks = Long_lists.map click (String.split_on_char ',' text) in
    if List.mem None clicks then None else Some (List.filter_map Fun.id clicks)

(* The recording host (JsCanvas.roc's recording_host): every effect and
   every read a line; the pointer rests at 200; [keys_down] are down. *)
let recording_host out keys_down : Canvas.host =
  {
    emit = (fun effect -> out (Canvas.line_of effect ^ "\n"));
    pointer =
      (fun axis ->
        let at = 200.0 in
        let name = match axis with Canvas.X -> "mouseX" | Canvas.Y -> "mouseY" in
        out (Printf.sprintf "read %s %s\n" name (Number_text.number_text at));
        at);
    key =
      (fun key ->
        let state = if List.mem key keys_down then Canvas.Down else Canvas.Up in
        out (Printf.sprintf "read keyIsDown %s %s\n" key (match state with Canvas.Down -> "down" | Canvas.Up -> "up"));
        state);
    collected = (fun _ -> ());
  }

(* The text at [position] of [texts], or "" past its end (JsCanvas.roc's
   text_or_none). *)
let text_or_none texts position = Option.value (List.nth_opt texts position) ~default:""

(* js-canvas on [src] for [frames] frames (JsCanvas.roc's record_program!
   and record_frames!): its exit code. [keys] is the `<keys>` argument
   split at its commas, a frame's set; [clicks] the clicks. *)
let js_canvas ~out ~frames ~keys ~clicks src =
  match compiled src Ast.Canvas with
  | Error line ->
    out line;
    1
  | Ok program -> (
    let limits (l : Canvas.run_limits_argument) : Vm.limits = { steps = l.steps; effects = l.effects } in
    let settings : Vm.settings =
      { library = Ast.Canvas; steps = Canvas.run_limits.steps; effects = Canvas.run_limits.effects; collecting = Vm.Doubling }
    in
    let session = ref (Vm.start_effect (recording_host out []) program settings) in
    let n = ref 0 in
    while !n < frames && Vm.waits !session do
      List.iter
        (fun click ->
          if click.frame = !n then begin
            out (Printf.sprintf "click %s %s\n" (Number_text.number_text click.x) (Number_text.number_text click.y));
            session := Vm.with_click !session click.x click.y
          end)
        clicks;
      let seconds = Events.frame_time !n in
      out (Printf.sprintf "frame %d %s\n" !n (Number_text.number_text seconds));
      let down = String.split_on_char '+' (text_or_none keys !n) in
      session := Vm.tick_effect (recording_host out down) !session seconds (limits Canvas.frame_limits);
      incr n
    done;
    match Vm.standing !session with
    | Vm.Running -> 0
    | Vm.Faulted why ->
      out ("js: " ^ why ^ "\n");
      1
    | Vm.Uncaught line ->
      out (line ^ "\n");
      1)

(* js-vm's command line (JsVm.roc's main!): [arguments] are the program's
   text, then its options; the exit code, 2 with the usage message for
   anything else. commands/js_vm.ml passes its argv; the compare passes the
   refresh's. *)
let js_vm_main ~out arguments =
  match arguments with
  | src :: words -> (
    match js_vm_options words with
    | Ok options -> js_vm ~out src options
    | Error _ ->
      out js_vm_usage;
      2)
  | [] ->
    out js_vm_usage;
    2

(* js-canvas's command line (JsCanvas.roc's main!): [arguments] are
   `<frames> "<program>" [<keys>] [<clicks>]`; the exit code, 2 with the
   usage message when the frames or the clicks don't parse. *)
let js_canvas_main ~out arguments =
  let usage () =
    out js_canvas_usage;
    2
  in
  match arguments with
  | count_text :: src :: _ -> (
    match (whole_number count_text, parsed_clicks (text_or_none arguments 3)) with
    | Some frames, Some clicks -> js_canvas ~out ~frames ~keys:(String.split_on_char ',' (text_or_none arguments 2)) ~clicks src
    | _ -> usage ())
  | _ -> usage ()
