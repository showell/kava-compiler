function put(xs       , k     )       {
  xs[k] = 1;
}
function g()      {
  const xs        = [];
  put(xs, 3);
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
