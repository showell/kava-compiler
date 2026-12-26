function grow(vs: i64[]): i64 cost constant {
  vs.push(0);
  return 0;
}
              
               
 
function f(xs: i64[]): i64 cost linear(xs.length) {
  const n0 = xs.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow(xs);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
