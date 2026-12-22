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
