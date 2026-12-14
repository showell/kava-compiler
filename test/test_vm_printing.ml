(* The VM's printing of values, and its refusal of a `__proto__` write,
   each program run as js-vm runs it (commands/vm_commands.ml), where no
   oracle input reaches the case. *)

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

let contains text piece =
  let n = String.length piece in
  let rec from i = i + n <= String.length text && (String.sub text i n = piece || from (i + 1)) in
  from 0

let check_refused what program refusal =
  let code, out = printed program in
  if code <> 0 && contains out refusal then incr passed
  else begin
    incr failures;
    Printf.printf "FAIL %s: exit %d, printed %S, wanted a refusal holding %S\n" what code out refusal
  end

(* An array nested [depth] deep, each a one-item array holding the last,
   turned into text. *)
let nested_array_text depth = Printf.sprintf {|let a = [1]; for (let i = 1; i < %d; i++) { a = [a]; } console.log("" + a);|} depth

let () =
  (* Turning an array into text refuses one nested past 1000; the near miss,
     1000 deep, turns. *)
  check_refused "an array nested 1001 deep is refused as text" (nested_array_text 1001) "unsupported: turning an array nested deeper than 1000 levels into text";
  check "near miss: an array nested 1000 deep turns into text" (nested_array_text 1000) "1\n";
  check_refused "a circular array is refused as text" {|let a = [1]; a.push(a); console.log("" + a);|} "unsupported: turning a circular array into text";
  check "near miss: one array twice side by side is no cycle" {|let b = [1]; let a = [b, b]; console.log("" + a);|} "1,1\n";
  (* A function named by an empty string key is anonymous, as node prints
     it; the near miss, a key "a", names it. *)
  check "a `\"\": function` property is anonymous" {|console.log({"": function(){}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\"() {}` method is anonymous" {|console.log({""() {}}[""]);|} "[Function (anonymous)]\n";
  check "a `\"\": () => 1` arrow is anonymous" {|const o = {"": () => 1}; console.log(o[""]);|} "[Function (anonymous)]\n";
  check "near miss: a `\"a\": function` property is named a" {|console.log({"a": function(){}}["a"]);|} "[Function: a]\n";
  (* A `__proto__` write sets the prototype in node, which the VM's objects
     lack, so it is refused rather than written as a plain property; the
     near miss, `proto`, is written. *)
  check_refused "a `__proto__` write is refused" {|const o = {}; o.__proto__ = { a: 1 }; console.log(o.a);|} "unsupported: writing `__proto__`, which sets an object's prototype";
  check_refused "a `[\"__proto__\"]` write is refused" {|const o = {}; o["__proto__"] = 1;|} "unsupported: writing `__proto__`, which sets an object's prototype";
  check "near miss: a `proto` write is a property" {|const o = {}; o.proto = 1; console.log(o.proto);|} "1\n";
  Printf.printf "%d of %d checks passed\n" !passed (!passed + !failures);
  if !failures > 0 then exit 1
