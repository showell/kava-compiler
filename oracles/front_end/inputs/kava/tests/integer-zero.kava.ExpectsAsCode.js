// An i32 or an i64 holds no -0 (kava/LANGUAGE.md, "No -0"): each operation
// whose JavaScript answer is -0 gives 0 in checked mode, as js-x86 and
// js-to-wasm give it, and as Roc's integers are. Strip mode is plain
// JavaScript, so node prints -0 there. The near misses: 0 and -1 written
// where an integer is wanted, and -0 in a `number` or an untyped place,
// which keep their -0.
function times(a     , b     )      {
  return a * b;
}
function rem(a     , b     )      {
  return a % b;
}
function negated(a     )      {
  return -a;
}
function negated32(a     )      {
  return -a;
}
function rem32(a     , b     )      {
  return a % b;
}
const zero      = 0;
const one      = -1;
print_line(`${times(0, -1)} ${times(-5, 0)} ${rem(-4, 2)} ${rem(-9007199254740991, -1)}`);
print_line(`${negated(0)} ${negated32(0)} ${rem32(-2147483648, -1)}`);
print_line(`${div_trunc(one, 2)} ${div_trunc(zero, -3)} ${div_floor(zero, -3)} ${div_trunc(one, -3)} ${div_floor(one, 3)}`);
let x      = 0;
x = -x;
print_line(`${x} ${1 / to_number(x)}`);
let m      = -5;
m *= 0;
print_line(`${m}`);
let r      = -6;
r %= 3;
print_line(`${r}`);
const n         = -0;
print_line(`${to_i64(n)} ${to_i32(n)} ${to_i64(-0)}`);
print_line(`${math_min(0, times(0, -1))} ${math_max(rem(-4, 2), 0)}`);
const items        = [times(0, -7), rem(-8, 4), negated(0)];
print_line(`${items.join(",")} ${items[0] + items[1]}`);
const small      = 0;
const near      = 0;
print_line(`${small} ${near} ${-1} ${n} ${-0}`);
const u = -0;
print_untyped(u, 1 / n);
function print_untyped(...values) {
  print_line(values.join(" "));
}
