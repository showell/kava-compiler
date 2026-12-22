function scan(n     )                     {
  let count      = 0;
  for (let j      = -1; j < n; ++j) ++count;
  return count;
}

              
             
 

print_line(`${scan(3)}`);