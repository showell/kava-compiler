// refused: cost: `scan(k)` at line 15 walks `k`, its claim's `k` at this call, which the claim's size `n` doesn't name, so nothing bounds it by n: claim `cost quadratic(n + k)`, or bound it in the function's `requires`, `k <= n` (line 15, column 41)
function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; i++) t++;
  return t;
}

              
             
 

function rows(k     , n     )                                                  {
  k = k + n;
  let t      = 0;
  for (let j      = 0; j < n; j++) t += scan(k);
  return t;
}

              
                
 
