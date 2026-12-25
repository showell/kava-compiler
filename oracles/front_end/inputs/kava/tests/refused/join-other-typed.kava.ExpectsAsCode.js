// Two typed arrays of different types agree on no type either: what `??`
// gives would be a value with none.
const xs: boolean[] = [true];
const ns: i64[] = [1];
const ys = xs ?? ns;
print_line(`${ys.length}`);
