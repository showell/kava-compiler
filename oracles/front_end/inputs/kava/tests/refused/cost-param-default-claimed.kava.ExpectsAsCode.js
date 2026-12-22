// Adversarial pass 13: the claimed function's own default value `c =
// [...xs]` copies xs at every call that leaves c out.
function main(xs, c = [...xs])               {
  return c.length;
}

              
                                 
 
print_line(`${main([1, 2])}`);
