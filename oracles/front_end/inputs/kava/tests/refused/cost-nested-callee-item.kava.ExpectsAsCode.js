function walk(g         )      {
  let t      = 0;
  for (const row of g) {
    for (const c of row) ++t;
  }
  return t;
}
function main(grid         )                                  {
  return walk(grid);
}
              
                                      
 
print_line(`${main([[1, 2], [3]])}`);
