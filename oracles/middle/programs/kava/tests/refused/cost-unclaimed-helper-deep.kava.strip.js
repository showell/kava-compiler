function k(g) {
  let t = 0;
  for (const x of g) ++t;
  return t;
}
function h(a, b) {
  return k(b);
}
function main(xs, ys) {
  return h(xs, ys);
}



console.log(`${main([1], [2])}`);
