// refused: cost: `xa.concat` at line 12 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 12, column 56)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let t      = 0;
  for (const x of xs) { const xa        = [1]; t += xa.concat(ys).length; }
  return t;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
