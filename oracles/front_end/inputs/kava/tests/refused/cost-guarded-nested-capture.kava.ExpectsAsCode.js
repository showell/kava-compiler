function g(a: i64[], b: i64[]): i64                       {
  const n0 = a.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) {
    s += 1;
    if (b.length < n0 * n0) grow();
  }
  return s;
  function grow(): void {
    add(b);
  }
  function add(p: i64[]): void {
    p.push(0);
  }
}
           
                        
 
function f(xs: i64[]): i64                        {
  return g(xs, xs);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
