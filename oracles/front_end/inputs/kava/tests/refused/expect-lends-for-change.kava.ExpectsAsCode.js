// refused: an `expect` only reads, so it can't hold `inout` (line 7, column 13)
function grow(      xs) {
  xs.push(1);
  return xs.length;
}
let ys = [];
       grow(      ys) === 1;
print_line(`${ys.length}`);
