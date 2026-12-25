// The near misses of refused/contract-default-*.kava: a pattern's default
// is a literal, and a value a function would have defaulted is passed at
// the call, where its `requires` is proved.
function q(x: i64): i64                 {
  return x % 4;
}
function h(a) {
  return a;
}
print_untyped(h(q(7)));
const [b = 7] = [];
print_untyped(b);
const { c = 7 } = {};
print_untyped(c);
let d = 0;
[d = 7] = [];
print_untyped(d);
const k = (e) => e;
print_untyped(k(q(7)));
const [[g = 7]] = [[]];
print_untyped(g);
for (const [f = 7] of [[]]) {
  print_untyped(f);
}
function m(n: i64, g: i64): i64                 {
  return g + q(n);
}
print_line(`${m(6, q(6))}`);
function print_untyped(...values) {
  print_line(values.join(" "));
}
