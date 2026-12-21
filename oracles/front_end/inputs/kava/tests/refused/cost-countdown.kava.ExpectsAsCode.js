// refused: cost: the loop at line 12 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 12, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let s      = 0;
  for (let i      = ys.length; i > 0; --i) s += i;
  return s + xs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
