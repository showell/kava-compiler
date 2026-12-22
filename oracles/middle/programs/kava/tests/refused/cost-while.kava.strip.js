function f(xs, ys) {
  let s = 0;
  let i = 0;
  while (i < ys.length) { s += i; ++i; }
  return s + xs.length;
}



console.log(`${f([1], [2])}`);
