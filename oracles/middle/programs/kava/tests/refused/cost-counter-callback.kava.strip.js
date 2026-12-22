function f(xs, ys) {
  let n = 0;
  xs.forEach((x) => { ++n; });
  let s = 0;
  for (let i = 0; i < n; ++i) s += 1;
  return s + xs.length;
}



console.log(`${f([1], [2])}`);
