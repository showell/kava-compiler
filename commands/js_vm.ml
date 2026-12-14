(* Hand-written, not generated. js-vm (roc-js-interpreter's
   js/roc/JsVm.roc) on the transpiled VM: one program's text in, what it
   logs out, as it logs it.

     js_vm.exe "<program>" [--collect-at-every-allocation] [--counts]

   Its body is commands/vm_commands.ml's js_vm_main. *)

let () =
  let out text =
    print_string text;
    flush stdout
  in
  exit (Vm_commands.js_vm_main ~out (List.tl (Array.to_list Sys.argv)))
