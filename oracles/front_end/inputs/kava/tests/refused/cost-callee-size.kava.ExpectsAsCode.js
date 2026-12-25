function total(vs: i64[]): i64                        {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}

function work(xs: i64[], ys: i64[]): i64                        {
  return total(ys) + xs.length;
}

               
                    
 

              
                              
 
