(* Hand-written, not generated. js-vm (roc-js-interpreter's
   js/roc/JsVm.roc) on the transpiled VM: one program's text in, what it
   logs out, as it logs it.

     js_vm.exe "<program>" [--collect-at-every-allocation] [--counts]

   Its body is driver/vm_commands.ml's js_vm. *)

let () =
  let out text =
    print_string text;
    flush stdout
  in
  match Array.to_list Sys.argv with
  | _ :: src :: words -> (
    match Vm_commands.js_vm_options_of words with
    | Ok options -> exit (Vm_commands.js_vm ~out src options)
    | Error _ ->
      out Vm_commands.js_vm_usage;
      exit 2)
  | _ ->
    out Vm_commands.js_vm_usage;
    exit 2
