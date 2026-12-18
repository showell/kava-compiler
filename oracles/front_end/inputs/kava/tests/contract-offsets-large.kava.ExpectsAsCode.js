// The near miss of kava/tests/refused/contract-offsets-overflow-*.kava:
// the same variable on both sides, with offsets whose difference I64 holds,
// so each clause is proved and the program runs.
function h(w     )                                                  {
  return w;
}
function caller(v     )      {
  return h(v);
}
function g(w     )                                                           {
  return w;
}
print_line(`${caller(1)} ${g(2)}`);
