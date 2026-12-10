function g(c         )      {
  const xs        = [];
  const ys        = [];
  (c ? xs : ys)[3] = 1;
  (xs || ys)[5] = 1;
  return xs.length;
}
console.log(g(true));
