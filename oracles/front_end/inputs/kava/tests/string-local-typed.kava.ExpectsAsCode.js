// A string local typed where it is declared: its `indexOf` is an i64, and
// `slice` takes it.
const SIZE: i32 = 2;
let text: string = "";
for (let i: i32 = 0; i < SIZE; ++i) text += "a. b ";
print_line(text.slice(0, text.index_of(".") + 1));
