// `fill` with no value writes `undefined` into every item. The near miss,
// a `fill` with its value, is holes-p21_fill_range.kava.
const xs            = [true, false];
xs.fill();
print_line(`${xs[0]}`);
