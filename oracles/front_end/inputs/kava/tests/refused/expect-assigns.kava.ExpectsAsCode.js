// refused: an `expect` only reads, so it can't hold `=` (line 3, column 11)
let x      = 1;
       (x = 5) === 5;
print_line(`${x}`);
