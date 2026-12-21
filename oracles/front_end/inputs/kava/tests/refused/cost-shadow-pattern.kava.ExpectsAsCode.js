// refused: cost: the loop at line 14 walks `xs.length`, and `xs` is destructured at line 13, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 14, column 5)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys          )                             {
  let s      = 0;
  if (s === 0) {
    const [xs] = ys;
    for (const x of xs) ++s;
  }
  return s + xs.length;
}

              
                                                                                                  
 
print_line(`${work([1, 2], ["ab", "c"])}`);
