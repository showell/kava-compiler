// Allocation churn: short-lived objects, each dead after one pass of a loop.
let total = 0;
for (let i = 0; i < 100000; i++) {
  const o = { a: i, b: i + 1, c: [i, i + 2] };
  total = (total + o.a + o.b + o.c[1]) % 1000000007;
}
console.log(total);
