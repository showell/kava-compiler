// refused: cost: the loop at line 4 steps by `step`, which kava can't prove is at least 1, so kava can't bound its trips by the claim `n`: add `step >= 1` to the function's `requires`, `step` a parameter it never writes (line 4, column 3)
function strided(n     , step     )                                                  {
  let t      = 0;
  for (let i      = 0; i < n; i += step) t++;
  return t;
}

                 
                
 

print_line(`${strided(6, 2)}`);
