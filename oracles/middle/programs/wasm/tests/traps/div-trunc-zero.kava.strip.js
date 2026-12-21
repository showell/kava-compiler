// trap: kava: i32 division by zero: `div_trunc`
// `divTrunc` by 0 traps.
function d(a, b) { return Math.trunc((a) / ( b)); }
console.log(`${d(7, 2)}`);
console.log(`${d(7, 0)}`);
