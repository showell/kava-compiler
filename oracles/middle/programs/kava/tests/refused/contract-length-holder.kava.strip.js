
function positive(n) {
  return n;
}
function drop(h) {
  h.a.pop();
}
function main(xs) {
  const holder = { a: xs };
  if (xs.length >= 1) {
    drop(holder);
    console.log(`${positive((xs.length))}`);
  }
}
main([1]);
