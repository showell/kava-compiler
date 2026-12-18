// refused: an `expect` only reads, so it can't hold `++` (line 3, column 9)
let n      = 1;
       n++ === 1;
print_line(`${n}`);
