// refused: defaults: `main`'s parameter `c` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 4, column 19)
// Adversarial pass 13: the claimed function's own default value `c =
// [...xs]` copies xs at every call that leaves c out.
function main(xs, c = [...xs])               {
  return c.length;
}

              
                                              
 
print_line(`${main([1, 2])}`);
