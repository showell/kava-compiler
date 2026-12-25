function widest(grid: i64[][]): i64                          {
  let w: i64 = 0;
  for (const row of grid) w = row.length;
  let t: i64 = 0;
  for (let i: i64 = 0; i < w; ++i) ++t;
  return t;
}
                
                                      
 
print_line(`${widest([[1, 2], [3]])}`);
