function walk(g: i64[][]): i64 {
  let t: i64 = 0;
  for (const row of g) {
    for (const c of row) ++t;
  }
  return t;
}
function main(grid: i64[][]): i64                             {
  return walk(grid);
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
