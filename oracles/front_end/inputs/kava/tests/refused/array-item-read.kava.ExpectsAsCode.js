// refused: fact left out: `rs[0]`: an item read of a { a: number[] }[] would share the item, which can change: pass it straight to a function's `lent` parameter (`f(lent rs[0])`), or loop with `for (const item of ...)`, where each item is lent in place (line 3, column 11)
const rs                    = [{ a: [1] }];
const r = rs[0];
print_line(`${r}`);
