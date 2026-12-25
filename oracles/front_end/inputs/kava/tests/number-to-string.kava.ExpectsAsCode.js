// A number's `toString`: with no radix and in radix 10 its text as
// `String` gives it (-0 as "0"), and in each radix from 2 to 36 a whole
// number's digits, `a` to `z` past 9, its sign before them, up to 2^53 in
// size; NaN and the infinities by their texts in any radix.
const n: i64 = 255;
const f: number = 0.1;
const z: number = -0;
print_line(`${n.to_string()} ${n.to_string(10)} ${n.to_string(16)} ${n.to_string(2)} ${n.to_string(36)} ${n.to_string(8)}`);
print_line(`${f.to_string()} ${f.to_string(10)} ${z.to_string()} ${z.to_string(2)} ${z.to_string(10)}`);
const big: number = 9007199254740992;
const negative: i64 = -255;
const zero: i64 = 0;
print_line(`${big.to_string(2)} ${big.to_string(36)} ${negative.to_string(16)} ${zero.to_string(7)} ${big.to_string()}`);
const nan: number = Number("x");
const inf: number = 1 / 0;
print_line(`${nan.to_string(16)} ${inf.to_string(2)} ${(-inf).to_string(3)} ${nan.to_string()}`);
let line: string = "";
for (let radix: i64 = 2; radix <= 36; ++radix) line = line + n.to_string(radix) + " ";
print_line(line);
function hex(x: i64): string {
  return x.to_string(16);
}
print_line(`${hex(48879)} ${hex(-1)} ${hex(4096)}`);
const half: number = -1.5;
print_line(`${half.to_string()} ${half.to_string(10)}`);
