function main(grid: i64[][]): i64                             {
  let t: i64 = 0;
  for (const row of grid) {
    const h: i64[][] = [];
    h.push(row);
    for (const r of h)
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
