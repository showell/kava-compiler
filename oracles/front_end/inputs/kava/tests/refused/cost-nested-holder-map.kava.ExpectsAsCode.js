function main(grid: i64[][]): i64                             {
  let t: i64 = 0;
  for (const row of grid) {
    const m: Map<i64, i64[]> = new Map();
    m.set(0, row);
    const r = m.get(0);
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
