// refused: cost: `scan(k)` at line 12 walks `k`, its claim's `k` at this call, which the claim's size `n` doesn't name, so nothing bounds it by n: `k` is a parameter of a function nested in this one, which no claim term can name: a claim names its own function's parameters alone (line 12, column 56)
function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function rows(k     , n     , m     )                                                         {
  let t      = 0;
  function inner(k     )                      { return scan(k); }
  t += inner(m);
  return t;
}
              
                   
 
print_line(`${scan(3)} ${rows(2, 4, 5)}`);
