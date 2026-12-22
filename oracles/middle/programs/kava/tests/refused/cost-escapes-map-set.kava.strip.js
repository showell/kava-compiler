function f(xs) {
  const n0 = xs.length;
  const m = new Map();
  m.set(0, xs);
  let s = 0;
  for (let i = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) m.get(0).push(0);
  }
  return s;
}



console.log(`${f([1, 2, 3])}`);
