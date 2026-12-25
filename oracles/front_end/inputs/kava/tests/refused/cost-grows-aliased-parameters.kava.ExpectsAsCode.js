function g(a: i64[], b: i64[]): i64                       {
  const n0 = a.length;
  let s: i64 = 0;
  for (const x of a) {
    s += 1;
    if (b.length < n0 * n0) b.push(0);
  }
  return s;
}
           
                        
 
function f(xs: i64[]): i64                        {
  return g(xs, xs);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
