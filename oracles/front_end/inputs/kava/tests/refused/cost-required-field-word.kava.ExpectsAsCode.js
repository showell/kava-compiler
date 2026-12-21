// refused: cost: `scan(k)` at line 11 walks `k`, its claim's `k` at this call, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + k)`, or bound it in the function's `requires`, `k <= xs.length` (line 11, column 10)
function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function rows(xs       , k     , length     )                                                            {
  return scan(k) + to_i32(xs.length);
}
              
                                                        
 
print_line(`${scan(3)} ${rows([1, 2], 2, 4)}`);
