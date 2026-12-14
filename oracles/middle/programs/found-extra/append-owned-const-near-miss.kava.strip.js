// append-owned-const's near miss, an owned `let`: the two append forms interleaved: Plus, PlusAssign, Plus, in source order.
let s = "";
s = s + "a";
s += "b";
s = s + "c";
console.log(s);
