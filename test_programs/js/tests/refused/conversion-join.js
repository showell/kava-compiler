// An object with its own toString, joined: node calls it ("1-O!").
console.log("before");
const o = { toString() { return "O!"; } };
console.log([1, o].join("-"));
