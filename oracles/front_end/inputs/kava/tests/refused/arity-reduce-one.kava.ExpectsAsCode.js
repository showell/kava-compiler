// refused: arity: `an array's reduce` takes exactly 2 arguments, and is given 1: pass the function and the initial value, `reduce(f, initial)` (line 3, column 24)
const xs        = [1, 2];
print_line(`${xs.reduce((a, b) => a + b)}`);
