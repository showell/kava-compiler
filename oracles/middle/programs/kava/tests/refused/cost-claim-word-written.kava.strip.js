function f(n) {
  let t = 0;
  n = n * n;
  for (let i = 0; i < n; ++i) ++t;
  return t;
}



console.log(`${f(4)}`);
