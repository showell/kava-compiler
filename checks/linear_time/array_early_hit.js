// indexOf and includes on an array whose match is near the front, asked
// once per item: each answer stops at its hit (audit item 7), so the loop
// is linear; a scan of the whole array after the hit makes it quadratic.
const n = __N__;
const a = [];
for (let i = 0; i < n; ++i) { a.push(i % 4); }
let t = 0;
for (let i = 0; i < n; ++i) { t += a.indexOf(i % 4) + (a.includes(3) ? 1 : 0); }
console.log(t);
