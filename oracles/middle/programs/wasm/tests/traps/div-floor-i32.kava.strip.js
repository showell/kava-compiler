// trap: kava: i32 overflow: `div_floor`
// `divFloor` of two i32s past i32's range traps: -2^31 / -1, the floor's own
// way (an i64's never does: quotient-edges.kava).
function d(a, b) { return Math.floor((a) / ( b)); }
console.log(`${d(-2147483647, -1)} ${d(-2147483648, 2)}`);
console.log(`${d(-2147483648, -1)}`);
