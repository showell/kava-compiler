// kava's own `indexOfFrom(s, t, start)` held to node over multi-byte
// text, whose places count UTF-16 units as JavaScript's `indexOf` counts
// them: a start of 0, inside the string, at its length and past it, and
// negative, which reads as 0. index-of-from.kava holds the same over ASCII.
const t = "aé日😀b日";
console.log(`${(t).indexOf( "日", 0)} ${(t).indexOf( "日", 3)} ${(t).indexOf( "b", 3)} ${(t).indexOf( "😀", 3)}`);
console.log(`${(t).indexOf( "z", 0)} ${(t).indexOf( "日", t.length)} ${(t).indexOf( "", t.length)}`);
let line = "";
for (let i = -2; i <= 8; i++) line = line + i + ":" + (t).indexOf( "日", i) + " ";
console.log(line);
