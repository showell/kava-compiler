function f(n: i32): i32 requires 0 <= n && n <= 1000 cost linear(n) {
  let t: i32 = 0;
  n = n * n;
  for (let i: i32 = 0; i < n; ++i) ++t;
  return t;
}
           
             
 
print_line(`${f(4)}`);
