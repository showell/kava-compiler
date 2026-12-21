// refused: cost: the claim subtracts `k`, but `k` is i64[]: a difference's smaller side is a number its `requires` bounds: take it as a number parameter, `k: i64` (line 4, column 38)
// A difference's smaller side is a number the function's `requires`
// bounds: an array subtracted is refused, naming a number parameter.
function f(xs       , k       )                                                                {
  let s      = 0;
  for (let i      = k.length; i < xs.length; ++i) s += 1;
  return s;
}
           
                                                      
 
print_line(`${f([1, 2, 3], [1])}`);
