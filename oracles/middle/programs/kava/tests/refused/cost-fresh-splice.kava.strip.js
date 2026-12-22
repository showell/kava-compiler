function f(xs) {
  // `unshift` grows it at the front: only `push(e)` grows a walked array.
  const b = [];
  for (const x of xs) b.unshift(x);
  let t = 0;
  for (const v of b) t += v;
  return t;
}



console.log(`${f([1, 2, 3])}`);
