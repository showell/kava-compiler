// refused: an `expect` only reads, so it can't hold `+=` (line 3, column 15)
let total      = 0;
       (total += 1) === 1;
console.log(total);
