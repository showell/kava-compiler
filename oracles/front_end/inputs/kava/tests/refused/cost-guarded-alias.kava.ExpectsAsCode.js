function g(a: i64[], b: i64[]): i64 cost linear(a.length) {
  const n0 = a.length;
  const c = b;
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) {
    s += 1;
    if (c.length < n0 * n0) c.push(0);
  }
  return s;
}
           
                        
 
function f(xs: i64[]): i64 cost linear(xs.length) {
  return g(xs, xs);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
