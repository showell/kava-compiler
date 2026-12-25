open Js_of_ocaml

let host : Js.Unsafe.any option ref = ref None

let connected () =
  match !host with
  | Some h -> h
  | None -> Roc.Crash.crash "playground: the page called the VM before `connect`"

let emit line = ignore (Js.Unsafe.meth_call (connected ()) "emit" [| Js.Unsafe.inject (Js.string line) |] : Js.Unsafe.any)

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

let report_ending session =
  emit (Printf.sprintf "memory cells %d %d" (Vm.cell_count session) (Vm.in_use_count session));
  emit
    (match Vm.standing session with
     | Vm.Faulted why -> "end faulted " ^ why
     | Vm.Uncaught said -> "end thrown " ^ said
     | Vm.Running -> if Vm.waits session then "end frame" else "end done")

let start_javascript src =
  match Front_end.resolved_program src Ast.Canvas with
  | Error (fault : Lexer.fault) ->
    emit (Printf.sprintf "end refused %s (line %d, column %d)" fault.why fault.position.line fault.position.column);
    Refused
  | Ok resolved -> (
    match Compile.program (Ast.block_without_expects resolved.tree) with
    | Error (Compile.Unsupported why) ->
      emit ("end refused " ^ why);
      Refused
    | Ok program ->
      let settings : Vm.settings =
        { library = Ast.Canvas; steps = Canvas.run_limits.steps; effects = Canvas.run_limits.effects; collecting = Vm.Doubling; arguments = [] }
      in
      let session = Vm.start_effect page_host program settings in
      report_ending session;
      Live session)

let kava_marker = "// Kava:"

let start src =
  model :=
    if String.starts_with ~prefix:kava_marker src then begin
      emit "end refused kava: this build has no kava yet: a Kava program waits for the playground to run kava's checks";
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
