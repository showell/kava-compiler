// refused: cost: `new Array` at line 5 has no cost in kava's table: give `main` no cost claim, or call a function the program declares or one the table names (see kava/README.md's cost table) (line 5, column 19)
function main(xs       , k     )                             {
  let c      = 0;
  for (let i      = 0; i < xs.length; i++) {
    const a = new Array(k);
    a.fill(0);
    c++;
  }
  return c;
}

              
                                                     
 
print_line(`${main([1, 2, 3], 2)}`);
