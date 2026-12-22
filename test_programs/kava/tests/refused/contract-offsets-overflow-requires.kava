// The two sides' offsets, 9000000000000000000 and its negation, differ by
// more than I64 holds: kava once crashed on the subtraction; it saturates now,
// so the clause is not proved (kava/tests/contract-offsets-large.kava is the
// near miss, accepted).
function h(w: i64): i64 requires w + 3000000000 * 3000000000 <= w - 3000000000 * 3000000000 {
  return w;
}
function caller(v: i64): i64 {
  return h(v);
}
print_line(`${caller(1)}`);
