// trap: kava: i32 division by zero: `div_floor` (div-floor-zero.kava, line 3, column 42)
// `divFloor` by 0 traps.
function d(a, b) { return Math.floor((a) / ( b)); }
console.log(`${d(-7, 2)}`);
console.log(`${d(7, 0)}`);
