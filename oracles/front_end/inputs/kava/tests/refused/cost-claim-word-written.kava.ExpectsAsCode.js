// refused: cost: the claim's size `n` names `n`, which the body writes at line 4, so the size the claim reads at entry isn't the one it walks: leave `n` as it is given (line 2, column 54)
function f(n     )                                                  {
  let t      = 0;
  n = n * n;
  for (let i      = 0; i < n; ++i) ++t;
  return t;
}
           
             
 
print_line(`${f(4)}`);
