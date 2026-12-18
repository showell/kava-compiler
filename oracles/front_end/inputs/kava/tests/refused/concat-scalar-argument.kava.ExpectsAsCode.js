// refused: type: `xs.concat(5)`: `concat` joins two arrays, and `5` is no array: push one value with `push(v)`, or pass an array, `xs.concat([v])` (line 5, column 19)
// A scalar argument is appended as an item, so the answer is no typed
// array: the near miss of concat.kava.
function joined(xs       )        {
  return xs.concat(5);
}
print_line(`${joined([1])}`);
