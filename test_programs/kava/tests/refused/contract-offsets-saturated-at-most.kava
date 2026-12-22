// A false `<=` whose offsets both pass I64: both saturate to I64's end,
// and kava once read their difference as 0 and proved it. The near miss is
// kava/tests/contract-offsets-small.kava.
function h(w: i64): i64 requires w + 5000000000 * 5000000000 <= w + 4000000000 * 4000000000 {
  return w;
}
function caller(v: i64): i64 {
  return h(v);
}
print_line(`${caller(1)}`);
