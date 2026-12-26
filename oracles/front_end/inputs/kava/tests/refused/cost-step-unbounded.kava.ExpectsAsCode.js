function strided(n: i32, step: i32): i32 requires 0 <= n && step >= 0 cost linear(n) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < n; i += step) ++t;
  return t;
}

                 
                
 

print_line(`${strided(6, 2)}`);
