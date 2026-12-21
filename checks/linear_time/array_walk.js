// The control: an array built by push, then walked by index. Linear
// before the text value; it shows the tripwire's ratio for a linear loop.
const n = __N__;
const a = [];
for (let i = 0; i < n; ++i) { a.push(i); }
let total = 0;
for (let i = 0; i < a.length; ++i) { total += a[i]; }
console.log(total);
