function g()      {
  const xs        = [1];
  (xs)[1] = 4;
  ((xs[2])) = 5;
  return xs.length;
}
print_line(`${g()}`);
