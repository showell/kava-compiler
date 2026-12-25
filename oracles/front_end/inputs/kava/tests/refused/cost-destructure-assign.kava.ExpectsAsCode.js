function total(vs: i64[]): i64                        {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: string[]): i64                        {
  let m;
  [m] = ys;
  let s: i64 = 0;
  for (const c of m) ++s;
  return s + xs.length;
}

              
                                              
 
print_line(`${work([1, 2], ["ab", "c"])}`);
