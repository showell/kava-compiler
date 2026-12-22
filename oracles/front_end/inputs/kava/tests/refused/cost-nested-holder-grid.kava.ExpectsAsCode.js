function main(grid         )                                  {
  let t      = 0;
  const g2          = [];
  for (const row of grid) g2.push(row);
  for (const r of g2) {
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
