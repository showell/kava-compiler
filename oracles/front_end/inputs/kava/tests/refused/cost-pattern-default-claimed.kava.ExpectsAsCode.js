// Adversarial pass 14: a head's default calls a claimed linear function on
// grid, once a trip.
function total(g: i64[][]): i64 cost linear(g.length) {
  let t: i64 = 0;
  for (let i: i64 = 0; i < g.length; ++i) t += 1;
  return t;
}

               
                                  
 

function heads(grid: i64[][]): i64 cost linear(grid.length) {
  let t: i64 = 0;
  for (const [a = total(grid)] of grid) ++t;
  return t;
}

               
                                  
 
print_line(`${heads([[], []])}`);
