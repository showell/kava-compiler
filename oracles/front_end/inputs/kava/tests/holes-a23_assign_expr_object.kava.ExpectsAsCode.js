function g()      {
  const xs        = [];
  let ys        = [];
  (ys = xs)[3] = 1;
  return xs.length;
}
console.log(g());
