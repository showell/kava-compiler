function id(a: i64[]): i64[] { return a; }
function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const zs = id(ys);
  let s: i64 = 0;
  for (const z of zs) s += z;
  return s + xs.length;
}
           
                              
 
print_line(`${f([1], [2])}`);
