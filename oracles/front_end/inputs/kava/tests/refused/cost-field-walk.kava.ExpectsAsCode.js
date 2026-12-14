// refused: cost: the loop at line 21 walks the length of `o.a`, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 21, column 3)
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
  const o               = { a: ys };
  let s      = 0;
  for (const z of o.a) s += z;
  return s + xs.length;
}

              
                                                                                          
 
