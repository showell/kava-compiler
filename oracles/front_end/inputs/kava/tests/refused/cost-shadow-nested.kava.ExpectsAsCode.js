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
