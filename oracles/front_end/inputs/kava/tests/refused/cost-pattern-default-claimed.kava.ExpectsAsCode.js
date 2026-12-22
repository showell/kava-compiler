// Adversarial pass 14: a head's default calls a claimed linear function on
// grid, once a trip.
function total(g         )                            {
  let t      = 0;
  for (let i      = 0; i < g.length; ++i) t += 1;
  return t;
}

               
                                  
 

function heads(grid         )                               {
  let t      = 0;
  for (const [a = total(grid)] of grid) ++t;
  return t;
}

               
                                  
 
print_line(`${heads([[], []])}`);
