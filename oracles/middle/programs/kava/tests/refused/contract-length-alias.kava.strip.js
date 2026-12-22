function positive(n) {
  return n;
}
function main(xs) {
  const ys = xs;
  if (xs.length >= 1) {
    ys.pop();
    console.log(`${positive((xs.length))}`);
  }
}
main([1]);
