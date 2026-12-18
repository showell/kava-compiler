let () =
  let out text =
    print_string text;
    flush stdout
  in
  exit (Vm_commands.js_vm_main ~out (List.tl (Array.to_list Sys.argv)))
