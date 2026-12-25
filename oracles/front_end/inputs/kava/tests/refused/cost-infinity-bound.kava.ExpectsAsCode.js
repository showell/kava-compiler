function total(vs: i64[]): i64                        {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs: i64[], ys: i64[]): i64                        {
  let s: number = 0;
  for (let i: number = 0; i < Infinity; ++i) {
    if (i >= to_number(ys.length)) break;
    s += i;
  }
  return to_i64(s) + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
