// refused: an `expect` only reads, so it can't hold `inout` (line 7, column 13)
function grow(      xs) {
  xs.push(1);
  return xs.length;
}
let ys = [];
                            
console.log(ys.length);
