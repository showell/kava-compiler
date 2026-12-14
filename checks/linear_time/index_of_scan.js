// A scan by indexOf from a moving position (the text value's T5: the search
// reads the value's bytes in place, from the position, with no copy).
const s = "a,".repeat(__N__ / 2);
let k = 0;
let n = 0;
while ((k = s.indexOf(",", k)) >= 0) { k++; n++; }
console.log(n);
