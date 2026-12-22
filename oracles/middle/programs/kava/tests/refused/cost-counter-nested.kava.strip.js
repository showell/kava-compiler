function f(xs, ys) {
  let n = 0;
  for (const x of xs) {
    for (const y of xs) ++n;
  }
  let s = 0;
  for (const x of xs) {
    for (let i = 0; i < n; ++i) s += 1;
  }
  return s;
}



console.log(`${f([1], [2])}`);
