// refused: an `expect` only reads, so it can't hold `.take(...)`, which changes what it is called on (line 4, column 9)
const m = new Map();
m.set("a", 1);
                         
print_line(`${m.size}`);
