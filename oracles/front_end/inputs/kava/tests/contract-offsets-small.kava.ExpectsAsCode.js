// The near misses of kava/tests/refused/contract-offsets-saturated-*.kava:
// the same clauses' shapes, true, with offsets I64 holds, each proved.
function less(w     )                                     {
  return w;
}
function greater(w     )                                     {
  return w;
}
function atMost(w     )                                      {
  return w;
}
function caller(v     )      {
  return less(v) + greater(v) + atMost(v);
}
print_line(`${caller(1)}`);
