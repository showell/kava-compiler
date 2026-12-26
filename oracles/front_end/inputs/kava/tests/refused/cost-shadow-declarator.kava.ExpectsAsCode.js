function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  if (s === 0) {
    let a = 0, xs = ys;
    for (const x of xs) s += x;
  }
  return s + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
