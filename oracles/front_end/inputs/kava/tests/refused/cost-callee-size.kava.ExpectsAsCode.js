function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}

function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  return total(ys) + xs.length;
}

               
                    
 

              
                              
 
