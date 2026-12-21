function g(n     )      {
  const xs        = [];
  for (let i      = n; i >= 0; --i) xs[i] = i;
  const v      = xs[0];
  return v;
}
print_line(`${g(3)}`);
