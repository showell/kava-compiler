// One trap: 2^32 * 2^32, whose int64 product wraps to 0, traps by its
// overflow (`jo`), after a product of two 2^26s.
function kept(x     )      {
  return x;
}
const big      = kept(4294967296);
const small      = kept(67108864);
console.log(small * small);
console.log(big * big);
