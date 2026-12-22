// A scalar argument is appended as an item, so the answer is no typed
// array: the near miss of concat.kava.
function joined(xs       )        {
  return xs.concat(5);
}
print_line(`${joined([1])}`);
