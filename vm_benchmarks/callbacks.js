// The callback path: arr.map, forEach, reduce and sort, each with a closure,
// over 10,000 items, 3 rounds (the design says 20; Roc's dev build takes
// 38 s at 20). The checksum holds the reduce's total, forEach's count and
// every place of the sorted array (a position-weighted sum, mod a prime).
const items = [];
for (let i = 0; i < 10000; i++) items.push((i * 7919) % 10007);
const offset = 3;
const prime = 1000000007;
let checksum = 0;
for (let round = 0; round < 3; round++) {
  const mapped = items.map((x) => x + offset + round);
  let big = 0;
  mapped.forEach((x) => {
    if (x > 5000) big = big + 1;
  });
  const total = mapped.reduce((acc, x) => acc + x, 0);
  const sorted = mapped.slice().sort((a, b) => a - b);
  let weighted = 0;
  for (let i = 0; i < sorted.length; i++) weighted = (weighted + sorted[i] * (i + 1)) % prime;
  checksum = (checksum + big + total + weighted) % prime;
}
console.log(checksum);
