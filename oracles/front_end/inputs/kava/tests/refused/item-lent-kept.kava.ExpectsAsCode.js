// refused: `xs[...]` is lent by `xs`, which is lent, and this use would keep it: use it in place (line 3, column 10)
function first(     xs) {
  return xs[0];
}
print_line(`${first([[1]])}`);
