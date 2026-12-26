function scan(k: i64): i64 cost linear(k) {
  let t: i64 = 0;
  for (let i: i64 = 0; i < k; ++i) t += 1;
  return t;
}
              
             
 
function f(xs: i64[]): i64 cost linear(xs.length) {
  let n: i64 = xs.length;
  for (const x of xs) n = xs.length + n;
  return scan(n);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
