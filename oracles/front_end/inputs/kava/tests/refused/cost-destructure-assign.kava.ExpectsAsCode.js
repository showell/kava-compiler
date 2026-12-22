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
