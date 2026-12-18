// refused: cost: the loop at line 14 walks `zs.length`, and `zs` holds `ys` (line 12), which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 14, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let zs        = [];
  zs &&= ys;
  let s      = 0;
  for (const z of zs) s += z;
  return s + xs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
