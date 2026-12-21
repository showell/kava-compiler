// trap: kava: to_i32 of 2.5 traps: no i32 holds it
// `toI32` of a number no i32 holds traps, its value in the message.
function c(x) { return (x); }
console.log(`${c(3)}`);
console.log(`${c(2.5)}`);
