function g()      {
  const xs        = [];
  let ys        = [];
  (ys = xs)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
