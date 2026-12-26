function f(xs: i64[]): i64 cost linear(xs.length) {
  let n: i64 = xs.length;
  let m: i64 = xs.length;
  for (const x of xs) { m = n + xs.length; n = m; }
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += 1;
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
