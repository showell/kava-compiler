function f(xs) {
  // A push in a callback runs as often as the callback is called.
  const ys = [];
  xs.forEach((a) => ys.push(1));
  let t = 0;
  for (const a of xs) {
    for (const y of ys) t += y;
  }
  return t;
}



console.log(`${f([1, 2, 3])}`);
