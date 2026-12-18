// refused: cost: the claim's size `xs.length` names `xs`, which the body writes at line 4, so the size the claim reads at entry isn't the one it walks: leave `xs` as it is given (line 2, column 39)
function f(xs       , ys       )                             {
  let s      = 0;
  xs = ys;
  for (const x of xs) s += x;
  return s;
}
           
                                                                                          
 
print_line(`${f([1], [2])}`);
