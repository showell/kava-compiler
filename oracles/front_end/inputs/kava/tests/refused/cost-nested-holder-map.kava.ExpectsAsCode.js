function main(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    const m                  = new Map();
    m.set(0, row);
    const r = m.get(0);
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
