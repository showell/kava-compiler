// refused: type: `xs` is number[], and the array it goes in has no type, so untyped code could change it: write it with a type: `const written: <its type> = ...` (line 3, column 14)
const xs           = [1];
const box = [xs];
print_line(`${box}`);
