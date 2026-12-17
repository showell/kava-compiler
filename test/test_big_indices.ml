(* Array indices and counts past a 31- or 32-bit int, each program run as
   js-vm runs it (commands/vm_commands.ml), the answers node's. The browser
   build (browser/compares/dune) runs this test too, under js_of_ocaml and
   wasm_of_ocaml, where an index past 2^30 or 2^31 passes the int: the
   answers must be the same on every target. *)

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

let () =
  (* Reads: an index at 2^31 - 1, 2^31, 2^32 - 2 (the last index) and 3e9,
     by number and by string, past the end; the near miss, index 1. *)
  check "a read past the end, by number"
    {|const a = [1, 2, 3]; console.log(a[2147483647], a[2147483648], a[4294967294], a[3000000000], a[1]);|}
    "undefined undefined undefined undefined 2\n";
  check "a read past the end, by string"
    {|const a = [1, 2, 3]; console.log(a["2147483647"], a["2147483648"], a["4294967294"], a["3000000000"], a["1"]);|}
    "undefined undefined undefined undefined 2\n";
  check "a string's character past the end" {|const s = "abc"; console.log(s[2147483647], s[4294967294], s["3000000000"], s[1]);|}
    "undefined undefined undefined b\n";
  (* A text past ASCII reads through its UTF-16 index, whose starts are
     32-bit ints on every target (Text_value.int32_holds). *)
  check "a non-ASCII string's units, and past the end"
    {|const s = "aé😀b"; console.log(s[1], s.charCodeAt(2), s.charCodeAt(3), s.length, s[4], s[2147483647]);|}
    "é 55357 56832 5 b undefined\n";
  (* `in` the VM refuses whatever the index, natively and in the browser. *)
  check_refused "`in` at 2^32 - 2" {|const a = [1, 2, 3]; console.log(4294967294 in a);|} "unsupported: `in`";
  (* Writes: past the end is a hole, refused on every target. *)
  check_refused "a write at 2^31 - 1" {|const a = [1]; a[2147483647] = 5;|} "an array with holes";
  check_refused "a write at 2^31" {|const a = [1]; a[2147483648] = 5;|} "an array with holes";
  check_refused "a write at 2^32 - 2" {|const a = [1]; a["4294967294"] = 5;|} "an array with holes";
  check "near miss: a write at the end grows the array" {|const a = [1]; a[1] = 5; console.log(a);|} "[ 1, 5 ]\n";
  (* An object's index keys in numeric order, past 2^31 as below it. *)
  check "index keys in numeric order"
    {|const o = {}; o["4294967294"] = 1; o["3000000000"] = 2; o["2147483648"] = 3; o["5"] = 4; o.x = 5; console.log(Object.keys(o));|}
    "[ '5', '2147483648', '3000000000', '4294967294', 'x' ]\n";
  (* split's limit is ToUint32: 2^32 is 0, 2^31 and -1 take every piece. *)
  check "split's limit 2^32 is 0" {|console.log("a,b".split(",", 4294967296));|} "[]\n";
  check "split's limit 2^31 takes all" {|console.log("a,b".split(",", 2147483648));|} "[ 'a', 'b' ]\n";
  check "split's limit -1 takes all" {|console.log("a,b".split(",", -1));|} "[ 'a', 'b' ]\n";
  check "near miss: split's limit 1" {|console.log("a,b".split(",", 1));|} "[ 'a' ]\n";
  Printf.printf "%d of %d checks passed\n" !passed (!passed + !failures);
  if !failures > 0 then exit 1
