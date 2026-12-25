function f(xs: i64[]): i64                           {
  const ys: i64[] = [];
  for (const a of xs) {
    for (const b of xs) ys.push(a * 31 + b);
  }
  ys.sort((p, q) => p - q);
  return ys[0];
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
