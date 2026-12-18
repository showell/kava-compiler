// refused: type: `xs` is boolean[], and it meets `ns` at `??` with no type in common, so untyped code could change it: `ns` is i64[], another type: keep the two apart, each in a local of its own type (line 6, column 12)
// Two typed arrays of different types agree on no type either: what `??`
// gives would be a value with none.
const xs            = [true];
const ns        = [1];
const ys = xs ?? ns;
print_line(`${ys.length}`);
