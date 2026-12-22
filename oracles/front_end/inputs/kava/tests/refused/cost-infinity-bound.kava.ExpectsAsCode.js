function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs       , ys       )                             {
  let s         = 0;
  for (let i         = 0; i < Infinity; ++i) {
    if (i >= to_number(ys.length)) break;
    s += i;
  }
  return to_i64(s) + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
