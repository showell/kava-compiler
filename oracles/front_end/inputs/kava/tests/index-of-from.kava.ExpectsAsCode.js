// kava's own `indexOfFrom(s, t, start)`, a string's search from a
// position, held to node over ASCII text: a start of 0, inside the string,
// at its length and past it, and negative, which reads as 0, as
// JavaScript's `indexOf` reads it. index-of-from-wide.kava holds the same
// over multi-byte text.
const s         = "abcabc";
print_line(`${indexOfFrom(s, "b", 0)} ${indexOfFrom(s, "b", 2)} ${indexOfFrom(s, "c", 5)} ${indexOfFrom(s, "c", 6)}`);
print_line(`${indexOfFrom(s, "", 6)} ${indexOfFrom(s, "", 9)} ${indexOfFrom(s, "a", 9)} ${indexOfFrom(s, "abc", 1)}`);
let line         = "";
for (let i      = -2; i <= 8; ++i) line = line + i + ":" + indexOfFrom(s, "bc", i) + " ";
print_line(line);
