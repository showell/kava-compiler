function spans(xs) {
  let t = 0;
  for (const x of xs) {
    for (let i = 0; i < x; ++i) ++t;
  }
  return t;
}



console.log(`${spans([1, 2])}`);
