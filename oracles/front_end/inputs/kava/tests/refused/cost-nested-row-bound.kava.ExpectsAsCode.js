function cells(grid         )                                  {
  let t      = 0;
  for (const row of grid) {
    for (let j      = 0; j < row.length; ++j) t += row[j];
  }
  return t;
}
               
                                      
 
print_line(`${cells([[1, 2], [3]])}`);
