function scan(k: i32): i32 requires 0 <= k cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function rows(k: i32, n: i32, m: i32): i32 requires 0 <= k && k <= n && 0 <= m cost linear(n) {
  let t: i32 = 0;
  function inner(k: i32): i32 requires 0 <= k { return scan(k); }
  t += inner(m);
  return t;
}
              
                   
 
print_line(`${scan(3)} ${rows(2, 4, 5)}`);
