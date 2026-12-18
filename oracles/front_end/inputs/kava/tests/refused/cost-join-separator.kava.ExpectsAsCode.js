// refused: cost: `join` with a separator that isn't a string literal at line 3 has no cost in kava's table: give `main` no cost claim, or call a method the table names (see kava/README.md's cost table) (line 3, column 13)
function main(xs       , s        )                             {
  return xs.join(s).length;
}

              
                                                                  
 
print_line(`${main([1, 2, 3], "-")}`);
