// `ns.fill(...[])` fills every item with `undefined`. The near miss, a
// `fill` with its value, is holes-p21_fill_range.kava.
const ns: i64[] = [1, 2];
ns.fill(...[]);
print_line(`${ns[0]}`);
