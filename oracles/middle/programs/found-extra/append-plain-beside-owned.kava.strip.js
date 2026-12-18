// A plain string's appends beside an owned one's: only the owned string's are listed.
let p = "";
let s = "";
p += "a";
s += "b";
p = p + "c";
s = s + "d";
console.log(`${p} ${s}`);
