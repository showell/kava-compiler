// The edges an integer kind must get right, held to node (wasm/SPLIT.md's
// lane 6; x86/README.md, "An integer kind"): ±2^31, 2^53's edges, -0 from a
// product and a remainder, `%` of negative dividends, division by 0, and
// counters that leave i32's range or pass 2^53. Every number here is an
// f64 today; a lowering that keeps some of them as integers must still
// print node's lines.
//
// Typed, a value that leaves i32's range is an i64, one that passes 2^53 a
// number, and a division a number's. A typed integer holds no -0
// (kava/LANGUAGE.md, "No -0"), so its product's and its remainder's -0 are 0,
// and the port is held to its checked build (integer-edges.checked.out).
let big      = 2147483647;
print_line(`${big + 1} ${-big - 1} ${-big - 2} ${big * 2}`);
let edge         = 9007199254740991;
print_line(`${edge + 1} ${edge + 2} ${-edge - 1} ${-edge - 2}`);
let zero      = 0;
print_line(`${zero * -1} ${-1 * zero} ${zero * -5 + 0} ${0 - zero}`);
print_line(`${-7 % 3} ${-6 % 3} ${7 % -3} ${-0 % 5} ${5 % -5}`);
print_line(`${1 / to_number(zero)} ${-1 / to_number(zero)} ${to_number(zero) / to_number(zero)} ${7 / 2}`);
let i      = 2147483640;
let steps      = 0;
while (i < 2147483660) {
  ++i;
  ++steps;
}
print_line(`${i} ${steps}`);
let j      = -2147483640;
while (j > -2147483660) {
  j -= 3;
}
print_line(`${j}`);
// Past 2^53 a double's + 1 rounds: k stops at 2^53.
let k         = 9007199254740980;
let n      = 0;
while (n < 15) {
  k = k + 1;
  ++n;
}
print_line(`${k} ${n}`);
let p         = 1;
for (let q      = 0; q < 40; ++q) {
  p = p * 3;
}
print_line(`${p}`);
let m      = 0;
for (let r      = 0; r < 10; ++r) {
  m = (m * 31 + r) % 1000003;
}
print_line(`${m}`);
let down      = 0;
for (let s      = 0; s < 5; ++s) {
  down = down - s;
}
print_line(`${down} ${down % 4} ${down * 0}`);
