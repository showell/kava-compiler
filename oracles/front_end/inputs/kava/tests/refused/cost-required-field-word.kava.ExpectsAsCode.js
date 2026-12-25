function scan(k: i32): i32                                {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function rows(xs: i32[], k: i32, length: i32): i32                                                       {
  return scan(k) + to_i32(xs.length);
}
              
                          
 
print_line(`${scan(3)} ${rows([1, 2], 2, 4)}`);
