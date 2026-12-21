// refused: cost: the loop at line 7 walks `half`, and `half` is given a value at line 5 whose size kava can't trace, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 7, column 3)
// A divisor that is no literal may be anything, even below 1, so the
// quotient is no part of the size: the near miss of cost/divided.kava.
function halved(xs       , k     )                             {
  const half = div_trunc(xs.length, k);
  let s      = 0;
  for (let i      = 0; i < half; ++i) s += i;
  return s;
}

                
                                                     
 

print_line(`${halved([4, 5, 6], 2)}`);
