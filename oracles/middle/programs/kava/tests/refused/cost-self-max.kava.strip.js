function f(xs) {
  let n = xs.length;
  for (const x of xs) n = Math.max(n, n + xs.length);
  let s = 0;
  for (let i = 0; i < n; ++i) s += 1;
  return s;
}



console.log(`${f([1, 2, 3])}`);
