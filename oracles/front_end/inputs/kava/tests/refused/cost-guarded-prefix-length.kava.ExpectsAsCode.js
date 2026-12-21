// refused: cost: the field `length` of `b`, a { length: i64 }, is written at line 7, and kava refuses every `length` written in a claimed function, so nothing bounds the size it sets by the claim: keep the count in a field of another name, `count` (line 7, column 33)
function g(a       , b                 )                            {
  const n0 = a.length;
  let s      = 0;
  for (let i      = 0; i < a.length; ++i) {
    s += 1;
    if (b.length < n0 * n0) ++b.length;
  }
  return s;
}
           
                                                                 
 
function f(xs       )                             {
  return g(xs, { length: 0 });
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
