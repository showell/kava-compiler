// The callback path: arr.map, forEach, reduce and sort, each with a closure,
// over 10,000 items, 5 rounds (the design says 20; Roc's dev build takes
// 38 s at 20).
const items = [];
for (let i = 0; i < 10000; i++) items.push((i * 7919) % 10007);
const offset = 3;
let checksum = 0;
for (let round = 0; round < 5; round++) {
  const mapped = items.map((x) => x + offset + round);
  let sum = 0;
  mapped.forEach((x) => {
    sum = sum + x;
  });
  const total = mapped.reduce((acc, x) => acc + x, 0);
  const sorted = mapped.slice().sort((a, b) => a - b);
  checksum = (checksum + sum + total + sorted[0] + sorted[5000] + sorted[9999]) % 1000000007;
}
console.log(checksum);
