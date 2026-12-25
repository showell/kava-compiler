function cells(grid: i64[][]): i64                             {
  let t: i64 = 0;
  for (const row of grid) {
    for (let j: i64 = 0; j < row.length; ++j) t += row[j];
  }
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
