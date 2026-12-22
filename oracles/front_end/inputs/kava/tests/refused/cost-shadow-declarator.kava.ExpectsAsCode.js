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
