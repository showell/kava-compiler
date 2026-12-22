// An i32's `+` past 2^31 - 1 traps, after a sum that fits.
function f(a, b) { return a + b; }
console.log(`${f(1, 2)}`);
function g(a, b) { return a + b; }
console.log(`${g(2147483647, 1)}`);
