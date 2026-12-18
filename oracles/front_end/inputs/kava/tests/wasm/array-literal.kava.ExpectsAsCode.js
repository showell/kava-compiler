// Array literals of numbers: their length, items read and written by
// index, a write at the length that appends, and the empty array.
const a           = [3, 1, 4, 1, 5];
print_line(`${a.length} ${a[0]} ${a[4]}`);
a[2] = 9;
a[5] = 2.5;
print_line(`${a.length} ${a[2]} ${a[5]}`);
const e           = [];
print_line(`${e.length}`);
e[0] = -0;
print_line(`${e.length} ${e[0]} ${e[-0]}`);
const b           = [0.1 + 0.2, 1 / 0, -1 / 0, 0 / 0, 1e21];
print_line(`${b[0]} ${b[1]} ${b[2]} ${b[3]} ${b[4]}`);
let i      = 1;
print_line(`${a[i + 1]} ${a[a.length - 1]}`);
print_line(`${a === a ? "same" : "other"} ${a !== b ? "other" : "same"} ${a === b ? "same" : "other"}`);
if (e) print_line("an array is truthy");
