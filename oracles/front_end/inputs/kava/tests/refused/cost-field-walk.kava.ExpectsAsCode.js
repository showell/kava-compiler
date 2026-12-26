function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function scan(k: i64): i64 cost linear(k) {
  let t: i64 = 0;
  for (let i: i64 = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const o: { a: i64[] } = { a: ys };
  let s: i64 = 0;
  for (const z of o.a) s += z;
  return s + xs.length;
}

              
                              
 
