(* Hand-written, not generated. js-canvas (roc-js-interpreter's
   js/roc/JsCanvas.roc), the canvas playground's recording host, on the
   transpiled VM: every effect and every read a line, `frame <n> <t>`
   before each tick.

     js_canvas.exe <frames> "<program>" [<keys>] [<clicks>]

   Its body is commands/vm_commands.ml's js_canvas_main. *)

let () =
  let out text =
    print_string text;
    flush stdout
  in
  exit (Vm_commands.js_canvas_main ~out (List.tl (Array.to_list Sys.argv)))
