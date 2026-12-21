// A string local typed where it is declared: its `indexOf` is an i64, and
// `slice` takes it.
const SIZE      = 2;
let text         = "";
for (let i      = 0; i < SIZE; ++i) text += "a. b ";
print_line(text.slice(0, text.index_of(".") + 1));
