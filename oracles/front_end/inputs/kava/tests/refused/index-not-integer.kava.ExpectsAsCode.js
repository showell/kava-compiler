// An index read's index is an integer: a number may hold a fraction.
function pick(xs          , k        )         {
  return xs[k];
}
print_line(`${pick([1, 2], 1)}`);
