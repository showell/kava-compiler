// refused: `v` is spent: it was handed over at line 4 (line 5, column 15)
const o = {};
let v = [1];
o.k =     v;
print_line(`${v}`);
