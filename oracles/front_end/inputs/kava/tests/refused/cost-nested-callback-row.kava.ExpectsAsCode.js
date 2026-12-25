function main(grid: string[]): i64                             {
  let t: i64 = 0;
  grid.for_each((row) => {
    for (const c of row) ++t;
  });
  return t;
}
              
                                    
 
print_line(`${main(["ab", "c"])}`);
