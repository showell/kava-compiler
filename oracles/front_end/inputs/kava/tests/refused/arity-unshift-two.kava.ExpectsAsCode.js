// refused: arity: `an array's unshift` takes exactly 1 argument, and is given 2: unshift one value a call, a loop for many (line 3, column 11)
const xs        = [3];
xs.unshift(1, 2);
print_line(`${xs.join(",")}`);
