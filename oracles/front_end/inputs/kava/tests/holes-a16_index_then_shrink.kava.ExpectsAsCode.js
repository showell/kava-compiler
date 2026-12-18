function shrink(xs       )      {
  xs.splice(0, 2);
  return 9;
}
function g()      {
  const xs        = [1, 2, 3];
  xs[xs.length - 1] = shrink(xs);
  return xs.length;
}
print_line(`${g()}`);
