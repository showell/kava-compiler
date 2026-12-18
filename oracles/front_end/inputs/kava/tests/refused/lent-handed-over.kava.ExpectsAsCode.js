// refused: `xs` is lent: it can't be handed over (line 3, column 14)
function copy(     xs) {
  const ys = xs;
  return ys.length;
}
print_line(`${copy([1])}`);
