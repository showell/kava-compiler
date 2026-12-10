function g()      {
  const xs        = [1];
  (xs?.reverse())[5] = 1;
  return xs.length;
}
console.log(g());
