// trap: kava: i32 remainder by zero: `%`
// An i32's `%` by 0 traps (JavaScript would give NaN).
function r(a, b) { return a % b; }
console.log(`${r(7, 2)}`);
console.log(`${r(7, 0)}`);
