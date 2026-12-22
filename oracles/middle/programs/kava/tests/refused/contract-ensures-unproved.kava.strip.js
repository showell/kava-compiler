function positive(x) {
  if (x < 0) return -x;
  return x;
}
console.log(`${positive(3)}`);
