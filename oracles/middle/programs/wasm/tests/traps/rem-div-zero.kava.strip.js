// trap: kava: i64 remainder by zero: `%`
// A `%` paired with the `divTrunc` after it (wasm/roc/LowerDivisions.roc)
// still traps on a 0 divisor, at the `%`, before the division.
function split(a, b) {
  const r = a % b;
  const q = Math.trunc((a) / ( b));
  return q * 1000 + r;
}
console.log(`${split(17, 5)}`);
console.log(`${split(17, 0)}`);
