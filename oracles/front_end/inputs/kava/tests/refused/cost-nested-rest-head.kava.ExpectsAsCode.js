function main(grid: i64[][]): i64                          {
  let t: i64 = 0;
  for (const [...rest] of grid) ++t;
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
