function main(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    const h          = [];
    h.push(row);
    for (const r of h)
    for (const c of r) ++t;
  }
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
