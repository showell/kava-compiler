function f(xs: i64[]): i64                        {
  const n0 = xs.length;
  let s: i64 = 0;
  for (const x of xs) {
    s += 1;
    if (xs.length < n0 * n0) xs.push(x);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
