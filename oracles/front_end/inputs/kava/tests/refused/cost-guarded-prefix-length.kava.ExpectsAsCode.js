function g(a: i64[], b: { length: i64 }): i64                       {
  const n0 = a.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) {
    s += 1;
    if (b.length < n0 * n0) ++b.length;
  }
  return s;
}
           
                                   
 
function f(xs: i64[]): i64                        {
  return g(xs, { length: 0 });
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
