function main(grid: i64[][]): i64                             {
  let t: i64 = 0;
  const g2: i64[][] = [];
  for (const row of grid) g2.push(row);
  for (const r of g2) {
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
