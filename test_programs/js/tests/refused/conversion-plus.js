// An object's valueOf, met by `+` with a string: node calls it ("n=5").
const o = { valueOf() { return 5; } };
console.log("before");
console.log("n=" + o);
