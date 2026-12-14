function g()      {
  const xs        = [];
  const k      = (xs[2] = 1);
  return k + xs.length;
}
console.log(g());
