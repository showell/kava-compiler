// A store whose target is wrapped in parentheses is the same store, and
// checked mode's patch finds its array and its `[` inside them (the final
// adversary's P4-M1): the near misses append at the length, a parenthesis
// round the array alone and round the whole target, then a store past the
// length stops the program.
function g()      {
  const xs        = [1];
  (xs)[1] = 4;
  ((xs[2])) = 5;
  print_line(`${xs.length}`);
  ((xs[9])) = 6;
  return xs.length;
}
print_line(`${g()}`);
