// `s = "x" + s` is no append (the owned string is on the right); the `+=` after it is one.
let s = "a";
s = "x" + s;
s += "b";
console.log(s);
