function strided(n: i32, step: i32): i32                                             {
  let t: i32 = 0;
  for (let i: i32 = 0; i < n; i += step) ++t;
  return t;
}

                 
                
 

print_line(`${strided(6, 2)}`);
