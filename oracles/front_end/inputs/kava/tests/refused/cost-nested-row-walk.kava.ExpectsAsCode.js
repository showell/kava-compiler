function cells(grid: i32[][]): i32                             {
  let t: i32 = 0;
  for (const row of grid) {
    for (const c of row) t += c;
  }
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
