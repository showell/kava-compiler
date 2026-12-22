function grow(p, ...rest) {
  return p;
}
function f(xs) {
  const n0 = xs.length;
  let s = 0;
  for (let i = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow(0, i);
  }
  return s;
}



console.log(`${f([1, 2, 3])}`);
