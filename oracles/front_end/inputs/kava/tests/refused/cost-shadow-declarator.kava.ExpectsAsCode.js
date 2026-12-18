// refused: cost: the loop at line 14 walks `xs.length`, and `xs` holds `ys` (line 13), which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 14, column 5)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let s      = 0;
  if (s === 0) {
    let a = 0, xs = ys;
    for (const x of xs) s += x;
  }
  return s + xs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
