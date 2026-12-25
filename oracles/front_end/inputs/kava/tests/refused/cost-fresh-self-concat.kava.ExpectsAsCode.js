function f(xs: i64[]): i64                           {
  // n items concatenated n times: n^2 long.
  const zs: i64[] = [];
  for (const a of xs) zs.push(1);
  let ys: i64[] = [];
  for (const a of xs) ys = ys.concat(zs);
  return ys.length;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
