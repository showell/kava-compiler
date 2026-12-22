function scan(k) {
  let t = 0;
  for (let i = 0; i < k; ++i) ++t;
  return t;
}



function rows(xs, k, length) {
  return scan(k) + (xs.length);
}



console.log(`${scan(3)} ${rows([1, 2], 2, 4)}`);
