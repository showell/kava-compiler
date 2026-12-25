function total(vs: i64[]): i64                        {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64                        {
  let t: i64 = 0;
  for (const x of xs) { const xa: i64[] = [1]; t += xa.concat(ys).length; }
  return t;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
