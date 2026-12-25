function scan(n: i64): i64                {
  let count: i64 = 0;
  for (let j: i64 = -1; j < n; ++j) ++count;
  return count;
}

              
             
 

print_line(`${scan(3)}`);