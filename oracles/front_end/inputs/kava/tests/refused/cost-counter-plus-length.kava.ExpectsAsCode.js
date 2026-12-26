function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let m: i64 = 0;
  m += ys.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < m; ++i) s += i;
  return s + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
