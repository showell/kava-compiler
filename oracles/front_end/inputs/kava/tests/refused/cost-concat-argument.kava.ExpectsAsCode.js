function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs       , ys       )                             {
  let t      = 0;
  for (const x of xs) { const xa        = [1]; t += xa.concat(ys).length; }
  return t;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
