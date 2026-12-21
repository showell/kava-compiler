// refused: cost: `scan(big)` at line 14 passes `big` for `k`, and `big` is given a value at line 13 whose size kava can't trace, so kava can't trace it to a size the claim `xs.length` names: pass a parameter or a local by name (line 14, column 22)
function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function f(xs       , ys       )                             {
  let t      = 0;
  for (const x of xs) t += x;
  const big      = ys[0];
  if (big >= 0) t += scan(big);
  return t;
}
           
                    
 
print_line(`${f([1], [2])}`);
