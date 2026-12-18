// refused: cost: the claim's size names `zz`, which is no parameter of `total`: a claim's size comes from its function's typed parameters alone: pass `zz` as a typed parameter, `zz: i64`, and claim it there (line 3, column 32)
// A claim's size names nothing the function takes: refused at the claim.
function total(xs       )                                  {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

               
                                                  
 

print_line(`${total([1, 2])}`);
