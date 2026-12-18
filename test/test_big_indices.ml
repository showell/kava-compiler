open Harness
open Printed

let () =
  check "a read past the end, by number"
    {|const a = [1, 2, 3]; console.log(a[2147483647], a[2147483648], a[4294967294], a[3000000000], a[1]);|}
    "undefined undefined undefined undefined 2\n";
  check "a read past the end, by string"
    {|const a = [1, 2, 3]; console.log(a["2147483647"], a["2147483648"], a["4294967294"], a["3000000000"], a["1"]);|}
    "undefined undefined undefined undefined 2\n";
  check "a string's character past the end" {|const s = "abc"; console.log(s[2147483647], s[4294967294], s["3000000000"], s[1]);|}
    "undefined undefined undefined b\n";
  check "a non-ASCII string's units, and past the end"
    {|const s = "aé😀b"; console.log(s[1], s.charCodeAt(2), s.charCodeAt(3), s.length, s[4], s[2147483647]);|}
    "é 55357 56832 5 b undefined\n";
  check_refused "`in` at 2^32 - 2" {|const a = [1, 2, 3]; console.log(4294967294 in a);|} "unsupported: `in`";
  check_refused "a write at 2^31 - 1" {|const a = [1]; a[2147483647] = 5;|} "an array with holes";
  check_refused "a write at 2^31" {|const a = [1]; a[2147483648] = 5;|} "an array with holes";
  check_refused "a write at 2^32 - 2" {|const a = [1]; a["4294967294"] = 5;|} "an array with holes";
  check "near miss: a write at the end grows the array" {|const a = [1]; a[1] = 5; console.log(a);|} "[ 1, 5 ]\n";
  check "index keys in numeric order"
    {|const o = {}; o["4294967294"] = 1; o["3000000000"] = 2; o["2147483648"] = 3; o["5"] = 4; o.x = 5; console.log(Object.keys(o));|}
    "[ '5', '2147483648', '3000000000', '4294967294', 'x' ]\n";
  check "split's limit 2^32 is 0" {|console.log("a,b".split(",", 4294967296));|} "[]\n";
  check "split's limit 2^31 takes all" {|console.log("a,b".split(",", 2147483648));|} "[ 'a', 'b' ]\n";
  check "split's limit -1 takes all" {|console.log("a,b".split(",", -1));|} "[ 'a', 'b' ]\n";
  check "near miss: split's limit 1" {|console.log("a,b".split(",", 1));|} "[ 'a' ]\n";
  finish "BIG INDICES"
