// A number's `toString`: with no radix and in radix 10 its text as
// `String` gives it (-0 as "0"), and in each radix from 2 to 36 a whole
// number's digits, `a` to `z` past 9, its sign before them, up to 2^53 in
// size; NaN and the infinities by their texts in any radix.
const n      = 255;
const f         = 0.1;
const z         = -0;
print_line(`${n.toString()} ${n.toString(10)} ${n.toString(16)} ${n.toString(2)} ${n.toString(36)} ${n.toString(8)}`);
print_line(`${f.toString()} ${f.toString(10)} ${z.toString()} ${z.toString(2)} ${z.toString(10)}`);
const big         = 9007199254740992;
const negative      = -255;
const zero      = 0;
print_line(`${big.toString(2)} ${big.toString(36)} ${negative.toString(16)} ${zero.toString(7)} ${big.toString()}`);
const nan         = Number("x");
const inf         = 1 / 0;
print_line(`${nan.toString(16)} ${inf.toString(2)} ${(-inf).toString(3)} ${nan.toString()}`);
let line         = "";
for (let radix      = 2; radix <= 36; radix++) line = line + n.toString(radix) + " ";
print_line(line);
function hex(x     )         {
  return x.toString(16);
}
print_line(`${hex(48879)} ${hex(-1)} ${hex(4096)}`);
const half         = -1.5;
print_line(`${half.toString()} ${half.toString(10)}`);
