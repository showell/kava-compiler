// trap: kava: i32 overflow: `div_trunc`
// `divTrunc` of two i32s past i32's range traps: -2^31 / -1.
function d(a, b) { return Math.trunc((a) / ( b)); }
console.log(`${d(-2147483647, -1)}`);
console.log(`${d(-2147483648, -1)}`);
