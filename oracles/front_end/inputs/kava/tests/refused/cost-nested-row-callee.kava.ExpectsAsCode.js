function total(vs: i32[]): i32                        {
  let s: i32 = 0;
  for (const v of vs) s += v;
  return s;
}
               
                                 
 
function cells(grid: i32[][]): i32                             {
  let t: i32 = 0;
  for (const row of grid) t += total(row);
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
