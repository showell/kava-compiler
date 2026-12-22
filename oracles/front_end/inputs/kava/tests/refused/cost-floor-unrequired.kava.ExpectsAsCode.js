function tail(xs       , k     , width     )                             {
  let count      = 0;
  const left      = k % width;
  for (let j      = left + 1; j < xs.length; ++j) ++count;
  return count;
}

              
                          
 

print_line(`${tail([1, 2, 3], 0, 3)}`);