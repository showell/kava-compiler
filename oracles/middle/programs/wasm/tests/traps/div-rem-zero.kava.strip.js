// trap: kava: i64 division by zero: `div_trunc`
// A `divTrunc` paired with the `%` after it (wasm/roc/LowerDivisions.roc)
// still traps on a 0 divisor, at the division.
function split(a, b) {
  const q = Math.trunc((a) / ( b));
  const r = a % b;
  return q * 1000 + r;
}
console.log(`${split(17, 5)}`);
console.log(`${split(17, 0)}`);
