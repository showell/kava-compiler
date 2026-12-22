// A local declared with no value has no type, so the two sides agree on
// none. The near miss, `u` typed where it is declared, is in joins.kava.
const xs            = [true, false];
let u;
const ys = true ? xs : u;
print_line(`${ys.length}`);
