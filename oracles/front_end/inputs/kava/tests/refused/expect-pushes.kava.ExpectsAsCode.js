// refused: an `expect` only reads, so it can't hold `.push(...)`, which changes what it is called on (line 3, column 10)
let xs = [1, 2];
       xs.push(3) === 3;
print_line(`${xs.length}`);
