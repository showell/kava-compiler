function put(xs       , k     )       {
  xs[k] = 1;
}
function g()      {
  const xs        = [];
  put?.(xs, "s");
  return xs.length;
}
print_line(`${g()}`);
