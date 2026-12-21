// refused: cost: `xs.flat_map` at line 3 has no cost in kava's table: give `pairs` no cost claim, or call a method the table names (see kava/README.md's cost table) (line 3, column 6)
function pairs(xs       )                               {
  xs.flat_map((x) => [x, x]);
  return xs;
}

               
                                                  
 
