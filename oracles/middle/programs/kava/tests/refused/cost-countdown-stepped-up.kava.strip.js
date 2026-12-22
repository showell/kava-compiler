function f(xs) {
  let s = 0;
  let r = 0;
  for (let i = xs.length; i > 0; --i) {
    s += 1;
    if (r < xs.length * xs.length) { ++r; ++i; }
  }
  return s;
}



console.log(`${f([1, 2, 3])}`);
