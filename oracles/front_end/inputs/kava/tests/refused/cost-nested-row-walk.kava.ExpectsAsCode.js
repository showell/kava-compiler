function cells(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    for (const c of row) t += c;
  }
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
