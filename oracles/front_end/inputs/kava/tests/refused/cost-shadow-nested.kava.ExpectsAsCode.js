// refused: cost: the loop at line 16 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 16, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  function g()      {
    const ys        = [];
    return ys.length;
  }
  let s      = 0;
  for (const y of ys) s += y;
  return s + g() + xs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
