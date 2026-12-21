// refused: type: `rs.for_each(a function)` hands the items of a { a: number }[] to untyped code, which could change them: loop with `for (const item of ...)`, where each item keeps its type (line 3, column 12)
const rs                  = [{ a: 1 }];
rs.for_each((r) => print_line(`${r}`));
