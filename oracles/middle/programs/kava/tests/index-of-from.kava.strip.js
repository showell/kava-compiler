// kava's own `indexOfFrom(s, t, start)`, a string's search from a
// position, held to node over ASCII text: a start of 0, inside the string,
// at its length and past it, and negative, which reads as 0, as
// JavaScript's `indexOf` reads it. index-of-from-wide.kava holds the same
// over multi-byte text.
const s = "abcabc";
console.log(`${(s).indexOf( "b", 0)} ${(s).indexOf( "b", 2)} ${(s).indexOf( "c", 5)} ${(s).indexOf( "c", 6)}`);
console.log(`${(s).indexOf( "", 6)} ${(s).indexOf( "", 9)} ${(s).indexOf( "a", 9)} ${(s).indexOf( "abc", 1)}`);
let line = "";
for (let i = -2; i <= 8; i++) line = line + i + ":" + (s).indexOf( "bc", i) + " ";
console.log(line);
