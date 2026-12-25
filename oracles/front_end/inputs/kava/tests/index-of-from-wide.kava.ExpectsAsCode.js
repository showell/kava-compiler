// kava's own `indexOfFrom(s, t, start)` held to node over multi-byte
// text, whose places count UTF-16 units as JavaScript's `indexOf` counts
// them: a start of 0, inside the string, at its length and past it, and
// negative, which reads as 0. index-of-from.kava holds the same over ASCII.
const t: string = "aé日😀b日";
print_line(`${index_of_starting_at(t, "日", 0)} ${index_of_starting_at(t, "日", 3)} ${index_of_starting_at(t, "b", 3)} ${index_of_starting_at(t, "😀", 3)}`);
print_line(`${index_of_starting_at(t, "z", 0)} ${index_of_starting_at(t, "日", t.length)} ${index_of_starting_at(t, "", t.length)}`);
let line: string = "";
for (let i: i64 = -2; i <= 8; ++i) line = line + i + ":" + index_of_starting_at(t, "日", i) + " ";
print_line(line);
