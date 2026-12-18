// refused: an `expect` only reads, so it can't hold `own` (line 6, column 13)
function kept(    t) {
  return t.length;
}
    let s = "a";
                         
print_line(`${s}`);
