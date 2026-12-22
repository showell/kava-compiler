// A record's `length` is whatever the record holds, so a loop counting
// up from it may start below 0: a length is an array's or a string's.
function spin(n     , o                 )                     {
  let count      = 0;
  for (let j      = o.length; j < n; ++j) ++count;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
