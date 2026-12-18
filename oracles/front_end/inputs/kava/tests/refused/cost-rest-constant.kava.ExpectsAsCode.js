// refused: cost: a spread `...` at line 3 costs linear(its value's length), so `main` can be linear, not the declared constant: claim `cost linear(xs.length)`, or take the spread out (line 3, column 13)
function main(xs)               {
  const [a, ...rest] = xs;
  return rest.length;
}

              
                                                  
 
print_line(`${main([1, 2, 3])}`);
