function f(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  let r: i64 = 0;
  for (let i: i64 = xs.length; i > 0; --i) {
    s += 1;
    if (r < xs.length * xs.length) { ++r; ++i; }
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
