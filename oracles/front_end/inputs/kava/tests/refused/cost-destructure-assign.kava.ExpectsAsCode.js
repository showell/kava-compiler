// refused: cost: the loop at line 14 walks `m.length`, and `m` is destructured at line 12, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 14, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys          )                             {
  let m;
  [m] = ys;
  let s      = 0;
  for (const c of m) ++s;
  return s + xs.length;
}

              
                                                                                         
 
print_line(`${work([1, 2], ["ab", "c"])}`);
