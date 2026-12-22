function id(a) { return a; }
function f(xs, ys) {
  const zs = id(ys);
  let s = 0;
  for (const z of zs) s += z;
  return s + xs.length;
}



console.log(`${f([1], [2])}`);
