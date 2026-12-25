// kava's own `indexOfFrom(s, t, start)`, a string's search from a
// position, held to node over ASCII text: a start of 0, inside the string,
// at its length and past it, and negative, which reads as 0, as
// JavaScript's `indexOf` reads it. index-of-from-wide.kava holds the same
// over multi-byte text.
const s: string = "abcabc";
print_line(`${index_of_starting_at(s, "b", 0)} ${index_of_starting_at(s, "b", 2)} ${index_of_starting_at(s, "c", 5)} ${index_of_starting_at(s, "c", 6)}`);
print_line(`${index_of_starting_at(s, "", 6)} ${index_of_starting_at(s, "", 9)} ${index_of_starting_at(s, "a", 9)} ${index_of_starting_at(s, "abc", 1)}`);
let line: string = "";
for (let i: i64 = -2; i <= 8; ++i) line = line + i + ":" + index_of_starting_at(s, "bc", i) + " ";
print_line(line);
