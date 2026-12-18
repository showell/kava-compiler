// var-move's near miss: `let t = s` is in the subset, and moves `s`.
let s = "a";
s += "b";
let t = s;
console.log(`${t}`);
