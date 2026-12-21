// refused: cost: the loop at line 15 walks `a.length`, and `a` holds `ys` (line 13), which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 15, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let zs        = [];
  let a        = [];
  zs = ys; a = zs;
  let s      = 0;
  for (const z of a) s += z;
  return s + xs.length + zs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
