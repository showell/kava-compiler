function from_start(n: i32, from: i32): i32                                   {
  let t: i32 = 0;
  for (let i: i32 = from; i < n; ++i) ++t;
  return t;
}

                    
                
 

print_line(`${from_start(3, 1)}`);
