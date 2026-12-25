// Chains of sums a compare ends that keep their range tests in line
// (x86/roc/TypedLowering.roc, `compared_chain` and `chain_moved`): an
// added slot as wide as an i64 (past the bound), an added slot written
// between its `+` and the compare (an assignment, not the declared and
// read-back shape), the sum written back into an added slot, a `<=`
// compare, and a string's `.length`. Each prints what checked mode does,
// its last line its trap.
function wide(xs: boolean[], n: i64, w: i64, a: i64): i64 {
  const t: i64 = n * w + a;
  if (t < xs.length) return t;
  return -1;
}
function written(xs: boolean[], n: i64, w: i64, a: i64): i64 {
  let b: i64 = a;
  const t: i64 = n * w + b;
  b = 0;
  if (t < xs.length) return t + b;
  return -1;
}
function back(xs: boolean[], n: i64, w: i64, a: i64): i64 {
  let b: i64 = a;
  b = n * w + b;
  if (b < xs.length) return b;
  return -1;
}
function most(xs: boolean[], n: i64, w: i64, a: i64): i64 {
  const t: i64 = n * w + a;
  if (t <= xs.length) return t;
  return -1;
}
function text(s: string, n: i64, w: i64, a: i64): i64 {
  const t: i64 = n * w + a;
  if (t < s.length) return t;
  return -1;
}
const xs: boolean[] = [true, false, true];
print_line(`${wide(xs, 1, 1, 1)}`);
print_line(`${wide(xs, 1, 1, 9007199254740990)}`);
print_line(`${written(xs, 1, 1, 1)}`);
print_line(`${written(xs, 1, 2, -3)}`);
print_line(`${back(xs, 1, 1, 1)}`);
print_line(`${back(xs, 2, 2, -2)}`);
print_line(`${most(xs, 1, 2, 1)}`);
print_line(`${most(xs, 2, 2, 0)}`);
print_line(`${text("abc", 1, 1, 0)}`);
print_line(`${text("abc", 2, 2, 0)}`);
print_line(`${most(xs, 1000000000, 1000000000, 0)}`);
