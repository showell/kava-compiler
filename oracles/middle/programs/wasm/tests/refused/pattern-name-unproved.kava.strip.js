// refused: not compiled yet: a for-of of anything but a string or an array into a name (line 4, column 12)
// Its near miss is wasm/tests/pattern-item-read.kava, the fix applied.
const rows = [[1, 2], [3, 4], [-5, 0.5]];
for (const [a, b] of rows) print_untyped(a, b);
function print_untyped(...values) {
  console.log(values.join(" "));
}
