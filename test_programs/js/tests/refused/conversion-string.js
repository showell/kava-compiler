// An object's own toString, met by String: node calls it ("P(3)").
const p = { x: 3, toString() { return "P(3)"; } };
console.log("before");
console.log(String(p));
