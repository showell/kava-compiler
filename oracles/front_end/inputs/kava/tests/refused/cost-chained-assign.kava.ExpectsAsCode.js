function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let zs: i64[] = [];
  let a: i64[] = [];
  zs = ys; a = zs;
  let s: i64 = 0;
  for (const z of a) s += z;
  return s + xs.length + zs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
