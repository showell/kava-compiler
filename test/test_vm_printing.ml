(* The VM's printing of values, each program run as js-vm runs it
   (commands/vm_commands.ml), where no oracle input reaches the case. *)

let failures = ref 0
let passed = ref 0

let printed program =
  let buffer = Buffer.create 64 in
  let options = match Vm_commands.js_vm_options [] with Ok options -> options | Error word -> failwith word in
  let code = Vm_commands.js_vm ~out:(Buffer.add_string buffer) program options in
  (code, Buffer.contents buffer)

let check what program expected =
  let code, out = printed program in
  if code = 0 && out = expected then incr passed
  else begin
    incr failures;
    Printf.printf "FAIL %s: exit %d, printed %S, wanted %S\n" what code out expected
  end

let () =
  (* A function named by an empty string key is anonymous, as node prints
     it; the near miss, a key "a", names it. *)
  check "a `\"\": function` property is anonymous" {|console.log({"": function(){}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\"() {}` method is anonymous" {|console.log({""() {}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\": () => 1` arrow is anonymous" {|const o = {"": () => 1}; console.log(o[""]);|} "[Function (anonymous)]\n";
  check "near miss: a `\"a\": function` property is named a" {|console.log({"a": function(){}}["a"]);|} "[Function: a]\n";
  Printf.printf "%d of %d checks passed\n" !passed (!passed + !failures);
  if !failures > 0 then exit 1
