// A false `<=` whose offsets both pass I64: both saturate to I64's end,
// and kava once read their difference as 0 and proved it. The near miss is
// kava/tests/contract-offsets-small.kava.
function h(w     )                                                                          {
  return w;
}
function caller(v     )      {
  return h(v);
}
print_line(`${caller(1)}`);
