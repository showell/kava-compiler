function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  let i: i64 = 0;
  while (i < ys.length) { s += i; ++i; }
  return s + xs.length;
}
           
                              
 
print_line(`${f([1], [2])}`);
