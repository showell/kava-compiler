function f(xs) {
  // n items concatenated n times: n^2 long.
  const zs = [];
  for (const a of xs) zs.push(1);
  let ys = [];
  for (const a of xs) ys = ys.concat(zs);
  return ys.length;
}



console.log(`${f([1, 2, 3])}`);
