// refused: cost: `scan(k)` at line 19 walks `k`, its claim's `k` at this call, which the claim's size `n` doesn't name, so nothing bounds it by n: claim `cost linear(n + k)`, or bound it in the function's `requires`, `k <= n` (line 19, column 14)
function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function helper()      {
  function rows(k     , n     )                                {
    return k + n;
  }
  return rows(1, 2);
}
function rows(k     , n     )                                     {
  let t      = 0;
  for (let j      = 0; j < n; ++j) ++t;
  return t + scan(k);
}
              
                
 
print_line(`${scan(3)} ${helper()} ${rows(9, 4)}`);
