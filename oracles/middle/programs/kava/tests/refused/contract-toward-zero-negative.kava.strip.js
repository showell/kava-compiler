function digit16(d) {
  return d;
}
function digit_sum(n) {
  let v = n;
  let sum = 0;
  while (v !== 0) {
    sum += digit16(v % 16);
    v = Math.trunc((v) / ( 16));
  }
  return sum;
}
console.log(`${digit_sum(-255)}`);
