// refused: type: `rs` is { a: i64 }[], and it meets `[...]` at `?:` with no type in common, so untyped code could change it: give the place the value goes to the type `{ a: i64 }[]`, so `[...]` takes it: `const <its name>: { a: i64 }[] = ...` (line 6, column 20)
// The same at `?:`, of an array of records: `qs[0] = 5` would put a number
// among them. The near miss gives the other side the type, in joins.kava.
const rs               = [{ a: 1 }];
const n      = rs.length;
const qs = n > 0 ? rs : [5];
print_line(`${qs.length}`);
