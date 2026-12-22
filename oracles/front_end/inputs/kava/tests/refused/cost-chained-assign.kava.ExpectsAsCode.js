function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs       , ys       )                             {
  let zs        = [];
  let a        = [];
  zs = ys; a = zs;
  let s      = 0;
  for (const z of a) s += z;
  return s + xs.length + zs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
