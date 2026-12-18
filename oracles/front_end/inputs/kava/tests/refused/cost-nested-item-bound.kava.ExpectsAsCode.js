// refused: cost: the loop at line 5 walks `x`, and `x` is an item of the array its loop at line 4 walks, and no claim names an item's size, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 5, column 5)
function spans(xs       )                                {
  let t      = 0;
  for (const x of xs) {
    for (let i      = 0; i < x; i++) t++;
  }
  return t;
}
               
                                              
 
print_line(`${spans([1, 2])}`);
