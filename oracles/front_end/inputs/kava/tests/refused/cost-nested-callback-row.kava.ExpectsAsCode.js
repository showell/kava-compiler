function main(grid          )                                  {
  let t      = 0;
  grid.for_each((row) => {
    for (const c of row) ++t;
  });
  return t;
}
              
                                    
 
print_line(`${main(["ab", "c"])}`);
