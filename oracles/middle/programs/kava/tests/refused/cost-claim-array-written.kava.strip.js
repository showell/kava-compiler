function f(xs, ys) {
  let s = 0;
  xs = ys;
  for (const x of xs) s += x;
  return s;
}



console.log(`${f([1], [2])}`);
