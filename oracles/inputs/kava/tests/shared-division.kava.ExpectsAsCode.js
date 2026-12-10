// `divTrunc` and `%` of the same two slots, one after the other, share
// one `idiv` (x86/roc/TypedLowering.roc, `shared_remainder`): every sign
// pair, i64's edge, a dividend smaller than its divisor, and two near
// misses that divide twice, a slot written between and the slots crossed.
function split(a     , b     )         {
  const q      = divTrunc(a, b);
  const r      = a % b;
  return q + " " + r;
}
function rewritten(a     , b     )         {
  let x      = a;
  const q      = divTrunc(x, b);
  x = x + 1;
  const r      = x % b;
  return q + " " + r;
}
function crossed(a     , b     )         {
  const q      = divTrunc(a, b);
  const r      = b % a;
  return q + " " + r;
}

console.log(split(17, 5), split(-17, 5), split(17, -5), split(-17, -5));
console.log(split(9007199254740991, 10), split(-9007199254740991, 7), split(5, 9));
console.log(rewritten(17, 5), crossed(3, 17));
