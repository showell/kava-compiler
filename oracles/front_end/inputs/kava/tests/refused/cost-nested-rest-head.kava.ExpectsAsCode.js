function main(grid         )                               {
  let t      = 0;
  for (const [...rest] of grid) ++t;
  return t;
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
