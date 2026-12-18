// refused: type: `**=` isn't built: write `x = x ** e` (line 4, column 1)
// `**=` on an i32: write `x = x ** e`.
let x      = 2;
x **= 3;
print_line(`${x}`);
