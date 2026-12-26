function scan(k: i32): i32 requires 0 <= k cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function f(xs: i32[], ys: i32[]): i32 cost linear(xs.length) {
  let t: i32 = 0;
  for (const x of xs) t += x;
  const big: i32 = ys[0];
  if (big >= 0) t += scan(big);
  return t;
}
           
                    
 
print_line(`${f([1], [2])}`);
