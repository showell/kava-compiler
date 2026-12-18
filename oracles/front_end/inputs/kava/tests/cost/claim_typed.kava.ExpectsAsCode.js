// The near miss of refused/cost-claim-untyped.kava: a claim measures its
// typed parameters, and a parameter it doesn't measure may stay untyped.
function total(xs       , label)                             {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

               
                                                       
 

print_line(`${total([1, 2], "w")}`);
