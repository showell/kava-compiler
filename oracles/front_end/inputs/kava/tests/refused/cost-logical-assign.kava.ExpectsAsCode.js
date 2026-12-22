function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs       , ys       )                             {
  let zs        = [];
  zs &&= ys;
  let s      = 0;
  for (const z of zs) s += z;
  return s + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
