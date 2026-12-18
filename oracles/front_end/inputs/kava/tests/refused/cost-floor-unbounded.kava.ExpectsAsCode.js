// refused: cost: the loop at line 4 counts from `from`, which kava can't prove is at least 0, so it can run more times than its bound: add `0 <= from` to the function's `requires`, `from` a parameter it never writes (line 4, column 3)
function from_start(n     , from     )                                        {
  let t      = 0;
  for (let i      = from; i < n; i++) t++;
  return t;
}

                    
                
 

print_line(`${from_start(3, 1)}`);
