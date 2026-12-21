// Allocation churn: short-lived objects, each dead after one pass of a loop.
// js_vm --counts shows it collecting: 196 collections, 1024 cells at most.
let total = 0;
for (let i = 0; i < 100000; ++i) {
  const o = { a: i, b: i + 1, c: [i, i + 2] };
  total = (total + o.a + o.b + o.c[0] + o.c[1]) % 1000000007;
}
console.log(total);
