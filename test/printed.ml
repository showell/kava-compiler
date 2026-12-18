let printed program =
  let buffer = Buffer.create 64 in
  let options = match Vm_commands.js_vm_options [] with Ok options -> options | Error word -> failwith word in
  let code = Vm_commands.js_vm ~out:(Buffer.add_string buffer) program options in
  (code, Buffer.contents buffer)

let check what program expected =
  let code, out = printed program in
  Harness.check (Printf.sprintf "%s: exit %d, printed %S, wanted %S" what code out expected) (code = 0 && out = expected)

let check_refused what program refusal =
  let code, out = printed program in
  Harness.check
    (Printf.sprintf "%s: exit %d, printed %S, wanted a refusal holding %S" what code out refusal)
    (code <> 0 && Roc.Rstr.find out refusal 0 <> None)
