function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                    
 
function work(xs       , ys       )                             {
  let m      = 0;
  m += ys.length;
  let s      = 0;
  for (let i      = 0; i < m; ++i) s += i;
  return s + xs.length;
}

              
                              
 
print_line(`${work([1, 2], [3, 4])}`);
