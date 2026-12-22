function small(q) {
  return q;
}
function share(a, b) {
  return small(Math.trunc((a) / ( b)));
}
console.log(`${share(50, 2)}`);
