// refused: cost: `total((ys))` at line 19 walks `ys.length`, its claim's `vs.length` at this call, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 19, column 10)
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
  return total((ys)) + xs.length;
}

              
                                                                                          
 
