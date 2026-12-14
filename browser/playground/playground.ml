(* Hand-written, not generated. The JavaScript playground's VM for the
   browser, compiled by wasm_of_ocaml (or js_of_ocaml): what
   roc-js-interpreter's js/roc/JsApp.roc is to the Roc page, over the same
   VM (vm/vm.ml) as commands/vm_commands.ml's js-canvas.

   JavaScript owns the clock and the inputs. The page calls `start(src)`
   once, then `frame(t)` a frame at a time, and `click(x, y)` queues a click
   for the next frame; this never runs a loop of its own. Each effect goes
   to the page as a line, Canvas.line_of's, the moment the program makes it,
   through the host object the page hands to `connect`: `host.emit(line)`,
   and the reads `host.pointer(axis)` (0 for x, 1 for y, a number back) and
   `host.key(name)` (a boolean back, true when down).

   The lines beside the effects are JsApp.roc's, byte for byte: `memory
   collected <cells> <in use before> <live>` after each collection, and at
   the end of every call that runs the program `memory cells <cells> <in
   use>`, then how it ended: `end frame`, `end done`, `end faulted <why>`,
   `end thrown <line>` or `end refused <why>`.

   Each call answers "" when it returned, or the message of the crash that
   stopped it (a Roc.Crash.Crash, or any other exception), which the
   page's runner reports as a crash, as js_runner.js reports a trap in the
   Roc wasm.

   A Kava program (its first line `// Kava:`) needs the middle's strip,
   which this build doesn't have yet: it is refused with one line. *)

open Js_of_ocaml

(* The host object the page connected: emit, pointer and key. *)
let host : Js.Unsafe.any option ref = ref None

let connected () =
  match !host with
  | Some h -> h
  | None -> Roc.Crash.crash "playground: the page called the VM before `connect`"

let emit line = ignore (Js.Unsafe.meth_call (connected ()) "emit" [| Js.Unsafe.inject (Js.string line) |] : Js.Unsafe.any)

(* JsApp.roc's page_host. *)
let page_host : Canvas.host =
  {
    emit = (fun effect -> emit (Canvas.line_of effect));
    pointer =
      (fun axis ->
        let n = match axis with Canvas.X -> 0.0 | Canvas.Y -> 1.0 in
        Js.float_of_number (Js.Unsafe.meth_call (connected ()) "pointer" [| Js.Unsafe.inject (Js.number_of_float n) |]));
    key =
      (fun key ->
        if Js.to_bool (Js.Unsafe.meth_call (connected ()) "key" [| Js.Unsafe.inject (Js.string key) |]) then Canvas.Down
        else Canvas.Up);
    collected = (fun { cells; before; live } -> emit (Printf.sprintf "memory collected %d %d %d" cells before live));
  }

type model = Live of Vm.session | Refused

let model = ref Refused

(* The lines that end a call: the heap's cells, then how the session stands
   (JsApp.roc's report_ending!). *)
let report_ending session =
  emit (Printf.sprintf "memory cells %d %d" (Vm.cell_count session) (Vm.in_use_count session));
  emit
    (match Vm.standing session with
     | Vm.Faulted why -> "end faulted " ^ why
     | Vm.Uncaught said -> "end thrown " ^ said
     | Vm.Running -> if Vm.waits session then "end frame" else "end done")

(* The JavaScript [src] parsed, compiled and started (JsApp.roc's
   start_javascript!). *)
let start_javascript src =
  match Front_end.resolved_program src Ast.Canvas with
  | Error (fault : Lexer.fault) ->
    emit (Printf.sprintf "end refused %s (line %d, column %d)" fault.why fault.position.line fault.position.column);
    Refused
  | Ok resolved -> (
    match Compile.program resolved.tree with
    | Error (Compile.Unsupported why) ->
      emit ("end refused " ^ why);
      Refused
    | Ok program ->
      let settings : Vm.settings =
        { library = Ast.Canvas; steps = Canvas.run_limits.steps; effects = Canvas.run_limits.effects; collecting = Vm.Doubling }
      in
      let session = Vm.start_effect page_host program settings in
      report_ending session;
      Live session)

let kava_marker = "// Kava:"

let start src =
  model :=
    if String.starts_with ~prefix:kava_marker src then begin
      emit "end refused kava: this build has no kava yet: a Kava program waits for the middle's strip";
      Refused
    end
    else start_javascript src

let frame seconds =
  match !model with
  | Live session ->
    let next = Vm.tick_effect page_host session seconds { steps = Canvas.frame_limits.steps; effects = Canvas.frame_limits.effects } in
    report_ending next;
    model := Live next
  | Refused -> Roc.Crash.crash "playground: the page calls frame only after `end frame`"

let click x y = match !model with Live session -> model := Live (Vm.with_click session x y) | Refused -> ()

(* [go ()] run, answering "" or the crash that stopped it. *)
let answered go =
  Js.string
    (match go () with
     | () -> ""
     | exception Roc.Crash.Crash why -> why
     | exception e -> Printexc.to_string e)

let () =
  Js.export "kavaPlayground"
    (Js.Unsafe.obj
       [|
         ("connect", Js.Unsafe.inject (Js.wrap_callback (fun (h : Js.Unsafe.any) -> host := Some h)));
         ("start", Js.Unsafe.inject (Js.wrap_callback (fun src -> answered (fun () -> start (Js.to_string src)))));
         ("frame", Js.Unsafe.inject (Js.wrap_callback (fun t -> answered (fun () -> frame (Js.float_of_number t)))));
         ( "click",
           Js.Unsafe.inject
             (Js.wrap_callback (fun x y -> answered (fun () -> click (Js.float_of_number x) (Js.float_of_number y)))) );
       |])
