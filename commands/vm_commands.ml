type counts_line = Printed | Left_out

type js_vm_options = { collecting : Vm.settings_collecting; counts_line : counts_line; program_arguments : string list }

let default_js_vm_options = { collecting = Vm.Doubling; counts_line = Left_out; program_arguments = [] }

let js_vm_options words =
  List.fold_left
    (fun so_far word ->
      match (so_far, word) with
      | Ok options, "--collect-at-every-allocation" -> Ok { options with collecting = Vm.Every_allocation }
      | Ok options, "--counts" -> Ok { options with counts_line = Printed }
      | Ok _, _ -> Error word
      | (Error _ as unknown), _ -> unknown)
    (Ok default_js_vm_options)
    words

let js_vm_usage = "usage: js-vm \"<program>\" [--collect-at-every-allocation] [--counts]\n"
let js_canvas_usage = "usage: js-canvas <frames> \"<program>\" [<keys>] [<clicks>]\n"

let fault_line (fault : Lexer.fault) =
  Printf.sprintf "js: %s (line %d, column %d)\n" fault.why fault.position.line fault.position.column

let compiled src library =
  match Front_end.resolved_program src library with
  | Ok resolved -> (
    match Compile.program (Ast.block_without_expects resolved.tree) with
    | Ok program -> Ok program
    | Error (Compile.Unsupported why) -> Error ("js: " ^ why ^ "\n"))
  | Error fault -> Error (fault_line fault)

let command_host out : Canvas.host =
  {
    emit = (function Canvas.Log line -> out (line ^ "\n") | _ -> Roc.Crash.crash "js-vm: the core library has no canvas builtin");
    pointer = (fun _ -> Roc.Crash.crash "js-vm: the core library has no mouseX or mouseY");
    key = (fun _ -> Roc.Crash.crash "js-vm: the core library has no keyIsDown");
    collected = (fun _ -> ());
  }

let console_line_limit = 1_000_000_000

let js_vm ~out src options =
  match compiled src Ast.Core with
  | Error line ->
    out line;
    1
  | Ok program -> (
    let outcome =
      Vm.run_effect (command_host out) program
        { library = Ast.Core; steps = 200000000; effects = console_line_limit; collecting = options.collecting; arguments = options.program_arguments }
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

type click = { frame : int; x : float; y : float }

let whole_number text = match Roc.U64.from_str text with Ok n -> Some n | Error _ -> None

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

let text_or_none texts position = Option.value (List.nth_opt texts position) ~default:""

let js_canvas ~out ~frames ~keys ~clicks src =
  match compiled src Ast.Canvas with
  | Error line ->
    out line;
    1
  | Ok program -> (
    let limits (l : Canvas.run_limits_argument) : Vm.limits = { steps = l.steps; effects = l.effects } in
    let settings : Vm.settings =
      { library = Ast.Canvas; steps = Canvas.run_limits.steps; effects = Canvas.run_limits.effects; collecting = Vm.Doubling; arguments = [] }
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
