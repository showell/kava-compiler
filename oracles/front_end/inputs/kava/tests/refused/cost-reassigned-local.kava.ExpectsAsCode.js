// refused: cost: the loop at line 22 walks `zs.length`, and `zs` holds `ys` (line 20), which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 22, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function scan(k     )                     {
  let t      = 0;
  for (let i      = 0; i < k; i++) t++;
  return t;
}
              
             
 
function work(xs       , ys       )                             {
  let zs = xs;
  zs = ys;
  let s      = 0;
  for (const z of zs) s += z;
  return s;
}

              
                                                                                          
 
