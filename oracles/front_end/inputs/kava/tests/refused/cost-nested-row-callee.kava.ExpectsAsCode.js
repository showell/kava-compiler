function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                 
 
function cells(grid         )                                  {
  let t      = 0;
  for (const row of grid) t += total(row);
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
