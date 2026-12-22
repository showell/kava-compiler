// refused: arity: `math_min` takes exactly 2 arguments, and is given 1: compare two at a time, `math_min(a, math_min(b, c))` (line 3, column 23)
const a      = 1;
print_line(`${math_min(a)}`);
