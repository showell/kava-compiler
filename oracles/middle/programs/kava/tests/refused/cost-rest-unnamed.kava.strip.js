function main(xs, ys) {
  let c = 0;
  for (let i = 0; i < xs.length; ++i) {
    const [a, ...rest] = ys;
    c += 1;
  }
  return c;
}




console.log(`${main([1, 2, 3], [4])}`);
