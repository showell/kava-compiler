// refused: type: `x` is string, and `n` is number: type `n` as `string` (line 4, column 21)
const xs           = ["a"];
for (const x of xs) {
  const n         = x;
  print_line(`${n}`);
}
