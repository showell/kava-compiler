// Where an append is placed: for `s = s + x`, its name is the right side's `s` and its operator the `+`; for `s += x`, both are the target's start, not the `+=` token's, wherever the `+=` is written.
let s = "";
s = s   +   "a";
  s    +=   "b";
console.log(s);
