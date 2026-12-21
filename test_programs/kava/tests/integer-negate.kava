// Unary `-` of an integer stays an integer in js-x86 (x86/roc/Lowering.roc,
// `negated_integer`): a negative literal argument, a negated parameter, a
// top-level const, at i32's and i64's edges. Where the operand may be 0,
// kava's trap makes the answer 0, never -0, as checked mode's is
// (kava/LANGUAGE.md, "No -0"); strip mode is plain JavaScript and prints -0
// there. An untyped -0 stays JavaScript's. The last line traps: -2^31 has no
// positive i32.
function inc(x: i64): i64 {
  return x + 1;
}
function inc32(x: i32): i32 {
  return x + 1;
}
function pair(a: i64, b: i64): i64 {
  return a * 10 + b;
}
function neg(x: i64): i64 {
  return -x;
}
function neg32(x: i32): i32 {
  return -x;
}
function show(v) {
  print_line(`${v}`);
}
function shown(x: i64): void {
  show(-x);
}
function inverse(x: i32): number {
  return 1 / -x;
}
function inverse64(x: i64): number {
  return 1 / to_number(-x);
}
function negatives(n: i64): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += -i;
  return s;
}
const low: i64 = -5;
const high: i64 = 7;
const low32: i32 = -2147483647;
print_line(`${inc(-1)} ${inc(1)} ${inc(low)} ${inc(high)} ${inc32(-1)} ${inc(-low)}`);
print_line(`${pair(-1, -2)} ${pair(2, -3)} ${pair(-4, 5)} ${pair(- -3, -low)}`);
print_line(`${inc(-9007199254740990)} ${neg(-9007199254740991)} ${neg(9007199254740991)}`);
print_line(`${neg(0)} ${neg32(0)} ${neg(-7)} ${neg32(low32)} ${neg32(-2147483647)}`);
const z: i64 = neg(0);
let w: i64 = 0;
w = -w;
print_line(`${z} ${w} ${inverse(0)} ${inverse64(0)} ${inverse(-2)} ${inverse64(4)}`);
shown(0);
shown(-3);
show(-0);
print_line(`${negatives(0)} ${negatives(1)} ${negatives(1000)}`);
print_line(`${neg32(-2147483648)}`);
