// Adversarial pass 13: an unclaimed helper's default value `c = [...a]`
// copies its first parameter, a cost the check never read.
function h(a, c = [...a]) {
  return c.length;
}

function main(xs)               {
  return h(xs);
}

              
                                 
 
print_line(`${main([1, 2])}`);
