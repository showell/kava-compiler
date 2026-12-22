function widest(grid         )                               {
  let w      = 0;
  for (const row of grid) w = row.length;
  let t      = 0;
  for (let i      = 0; i < w; ++i) ++t;
  return t;
}
                
                                      
 
print_line(`${widest([[1, 2], [3]])}`);
