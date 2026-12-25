// `x < x` with an offset past I64: the product saturates to I64's end, and
// kava once subtracted the two ends (-1) and proved it. An offset at I64's
// end leaves the difference unbounded, so it is not proved. The near miss,
// small offsets, is kava/tests/contract-offsets-small.kava, accepted.
function h(w: i64): i64                                                                    {
  return w;
}
function caller(v: i64): i64 {
  return h(v);
}
print_line(`${caller(1)}`);
