// `divTrunc` and `%` of the same two slots, one after the other, share
// one `idiv` (x86/roc/TypedLowering.roc, `shared_remainder`): every sign
// pair, i64's edge, a dividend smaller than its divisor, and two near
// misses that divide twice, a slot written between and the slots crossed.
function split(a     , b     )         {
  const q      = div_trunc(a, b);
  const r      = a % b;
  return q + " " + r;
}
function rewritten(a     , b     )         {
  let x      = a;
  const q      = div_trunc(x, b);
  x = x + 1;
  const r      = x % b;
  return q + " " + r;
}
function crossed(a     , b     )         {
  const q      = div_trunc(a, b);
  const r      = b % a;
  return q + " " + r;
}

print_line(`${split(17, 5)} ${split(-17, 5)} ${split(17, -5)} ${split(-17, -5)}`);
print_line(`${split(9007199254740991, 10)} ${split(-9007199254740991, 7)} ${split(5, 9)}`);
print_line(`${rewritten(17, 5)} ${crossed(3, 17)}`);
