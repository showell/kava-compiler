// Adversarial pass 13: an unclaimed helper's parameter pattern `[...r]`
// copies what it is given, a cost the check never priced.
function h([...r]) {
  return r.length;
}

function main(xs: string, ys: i64[]): i64 cost linear(ys.length) {
  h(xs); return ys.length;
}

              
                                                
 
print_line(`${main("ab", [3])}`);
