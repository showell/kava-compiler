// The `>` twin of contract-offsets-saturated-less.kava: `x > x` with an
// offset past I64, once proved by subtracting I64's ends. The near miss is
// kava/tests/contract-offsets-small.kava.
function h(w     )                                                                         {
  return w;
}
function caller(v     )      {
  return h(v);
}
print_line(`${caller(1)}`);
