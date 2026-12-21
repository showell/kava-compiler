// refused: cost: the loop at line 12 counts in a form kava can't judge, so kava can't trace its trips to a size the claim `xs.length` names: write `for (let i = 0; i < e; ++i)` or `for (const x of e)` (line 12, column 3)
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                                  
 
function work(xs       , ys       )                             {
  let s      = 0;
  for (let i      = 0; i !== ys.length; ++i) s += i;
  return s + xs.length;
}

              
                                                                                          
 
print_line(`${work([1, 2], [3, 4])}`);
