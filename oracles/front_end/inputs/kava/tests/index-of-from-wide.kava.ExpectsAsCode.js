// kava's own `indexOfFrom(s, t, start)` held to node over multi-byte
// text, whose places count UTF-16 units as JavaScript's `indexOf` counts
// them: a start of 0, inside the string, at its length and past it, and
// negative, which reads as 0. index-of-from.kava holds the same over ASCII.
const t         = "aé日😀b日";
print_line(`${indexOfFrom(t, "日", 0)} ${indexOfFrom(t, "日", 3)} ${indexOfFrom(t, "b", 3)} ${indexOfFrom(t, "😀", 3)}`);
print_line(`${indexOfFrom(t, "z", 0)} ${indexOfFrom(t, "日", t.length)} ${indexOfFrom(t, "", t.length)}`);
let line         = "";
for (let i      = -2; i <= 8; i++) line = line + i + ":" + indexOfFrom(t, "日", i) + " ";
print_line(line);
