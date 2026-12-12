(* Hand-written, not generated. js-canvas (roc-js-interpreter's
   js/roc/JsCanvas.roc), the canvas playground's recording host, on the
   transpiled VM: every effect and every read a line, `frame <n> <t>`
   before each tick.

     js_canvas.exe <frames> "<program>" [<keys>] [<clicks>]

   Its body is driver/vm_commands.ml's js_canvas. *)

let () =
  let out text =
    print_string text;
    flush stdout
  in
  let usage () =
    out Vm_commands.js_canvas_usage;
    exit 2
  in
  let arguments = List.tl (Array.to_list Sys.argv) in
  match arguments with
  | count_text :: src :: _ -> (
    match (Vm_commands.whole_number count_text, Vm_commands.parsed_clicks (Vm_commands.text_or_none arguments 3)) with
    | Some frames, Some clicks ->
      let keys = String.split_on_char ',' (Vm_commands.text_or_none arguments 2) in
      exit (Vm_commands.js_canvas ~out ~frames ~keys ~clicks src)
    | _ -> usage ())
  | _ -> usage ()
