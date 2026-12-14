// refused: cost: the loop at line 20 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 20, column 3)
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
  let s      = 0;
  for (const y of (ys)) s += y;
  return s + xs.length;
}

              
                                                                                          
 
