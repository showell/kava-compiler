// A difference's smaller side is a number the function's `requires`
// bounds: an array subtracted is refused, naming a number parameter.
function f(xs: i64[], k: i64[]): i64 cost linear(xs.length - k) requires k.length <= xs.length {
  let s: i64 = 0;
  for (let i: i64 = k.length; i < xs.length; ++i) s += 1;
  return s;
}
           
                        
 
print_line(`${f([1, 2, 3], [1])}`);
