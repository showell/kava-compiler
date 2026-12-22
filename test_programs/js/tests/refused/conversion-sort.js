// A sort without a comparator orders by text: node calls each toString.
const b = { toString() { return "b"; } };
const a = { toString() { return "a"; } };
console.log([b, a].sort().length);
