// The same at `?:`, of an array of records: `qs[0] = 5` would put a number
// among them. The near miss gives the other side the type, in joins.kava.
const rs               = [{ a: 1 }];
const n      = rs.length;
const qs = n > 0 ? rs : [5];
print_line(`${qs.length}`);
