// refused: cost: the loop at line 5 walks `row.length`, which the claim's size `grid.length` doesn't name, so nothing bounds it by n: `row` is a parameter of a function nested in this one, which no claim term can name: a claim names its own function's parameters alone (line 5, column 5)
function main(grid          )                                  {
  let t      = 0;
  grid.for_each((row) => {
    for (const c of row) ++t;
  });
  return t;
}
              
                                                 
 
print_line(`${main(["ab", "c"])}`);
