// refused: cost: the claim's size `to - from` isn't a sum of names and `.length`s, `xs.length + k`, or a difference `a - b` only when the function's `requires` proves `0 <= b` and `b <= a`: write the size as one (line 2, column 70)
function f(from     , to     )                                                              {
  let t      = 0;
  for (let i      = from; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(4, 1)}`);
