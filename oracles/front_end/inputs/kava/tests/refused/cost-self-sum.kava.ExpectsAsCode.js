function f(xs: i64[]): i64 cost linear(xs.length) {
  let n: i64 = xs.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) {
    s += 1;
    if (n < xs.length * xs.length) n = 1 + n;
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
