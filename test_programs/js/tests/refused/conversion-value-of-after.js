// A template meets an object whose `toString` is no function: node passes
// over it to its `valueOf`, a function, and calls it (it prints 7).
console.log("before");
const o = { toString: 1, valueOf() { return 7; } };
console.log(`${o}`);
