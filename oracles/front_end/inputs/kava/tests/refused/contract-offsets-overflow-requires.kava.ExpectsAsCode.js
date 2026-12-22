// The two sides' offsets, 9000000000000000000 and its negation, differ by
// more than I64 holds: kava once crashed on the subtraction; it saturates now,
// so the clause is not proved (kava/tests/contract-offsets-large.kava is the
// near miss, accepted).
function h(w     )                                                                          {
  return w;
}
function caller(v     )      {
  return h(v);
}
print_line(`${caller(1)}`);
