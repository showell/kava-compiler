function h(g) {
  let t = 0;
  for (const x of g) ++t;
  return t;
}
function main(xs, ys) {
  return h(ys);
}



console.log(`${main([1], [2])}`);
