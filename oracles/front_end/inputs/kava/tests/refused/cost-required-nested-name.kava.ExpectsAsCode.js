function scan(k: i32): i32                                {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function helper(): i32 {
  function rows(k: i32, n: i32): i32                           {
    return k + n;
  }
  return rows(1, 2);
}
function rows(k: i32, n: i32): i32                                {
  let t: i32 = 0;
  for (let j: i32 = 0; j < n; ++j) ++t;
  return t + scan(k);
}
              
                
 
print_line(`${scan(3)} ${helper()} ${rows(9, 4)}`);
