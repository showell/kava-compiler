// Map: 50,000 sets and gets, on number keys and on text keys. Building each
// text key ("key" + i) is part of the benchmark.
const byNumber = new Map();
const byText = new Map();
for (let i = 0; i < 50000; ++i) {
  byNumber.set(i, i * 2);
  byText.set("key" + i, i * 3);
}
let sum = 0;
for (let i = 0; i < 50000; ++i) {
  sum = sum + byNumber.get(i) + byText.get("key" + i);
}
console.log(sum, byNumber.size, byText.size);
