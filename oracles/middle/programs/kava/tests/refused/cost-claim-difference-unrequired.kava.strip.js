function f(from, to) {
  let t = 0;
  for (let i = from; i < to; ++i) ++t;
  return t;
}



console.log(`${f(1, 4)}`);
