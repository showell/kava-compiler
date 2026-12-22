function byte(b) {
  return b;
}
function low(d) {
  return byte(d & -1);
}
console.log(`${low(7)}`);
