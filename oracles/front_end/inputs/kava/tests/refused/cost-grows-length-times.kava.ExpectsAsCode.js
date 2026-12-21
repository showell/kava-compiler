// refused: cost: the field `length` of `rs`, a { length: i64 }, is written at line 7, and kava refuses every `length` written in a claimed function, so nothing bounds the size it sets by the claim: keep the count in a field of another name, `count` (line 7, column 33)
function f(xs       , rs                 )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) rs.length *= 2;
  }
  return s;
}
           
                                                                 
 
print_line(`${f([1, 2, 3], { length: 0 })}`);
