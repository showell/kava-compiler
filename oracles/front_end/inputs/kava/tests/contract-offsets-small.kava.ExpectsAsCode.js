// The near misses of kava/tests/refused/contract-offsets-saturated-*.kava:
// the same clauses' shapes, true, with offsets I64 holds, each proved.
function less(w: i64): i64                                {
  return w;
}
function greater(w: i64): i64                                {
  return w;
}
function atMost(w: i64): i64                                 {
  return w;
}
function caller(v: i64): i64 {
  return less(v) + greater(v) + atMost(v);
}
print_line(`${caller(1)}`);
