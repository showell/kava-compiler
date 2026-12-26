function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  function g(): i64 {
    const ys: i64[] = [];
    return ys.length;
  }
  let s: i64 = 0;
  for (const y of ys) s += y;
  return s + g() + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
