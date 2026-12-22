// The `>` twin of contract-offsets-saturated-less.kava: `x > x` with an
// offset past I64, once proved by subtracting I64's ends. The near miss is
// kava/tests/contract-offsets-small.kava.
function h(w: i64): i64 requires w + 4000000000 * 4000000000 > w + 4000000000 * 4000000000 {
  return w;
}
function caller(v: i64): i64 {
  return h(v);
}
print_line(`${caller(1)}`);
