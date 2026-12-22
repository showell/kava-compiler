// A claim's size names nothing the function takes: refused at the claim.
function total(xs       )                                  {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
