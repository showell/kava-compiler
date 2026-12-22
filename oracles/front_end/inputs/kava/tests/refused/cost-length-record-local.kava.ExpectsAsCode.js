// A local given a record's `length` is no length either, however it is
// summed: `o.length + 0` is at least 0 only when `o.length` is.
function spin(n     , o                 )                     {
  let count      = 0;
  const start      = o.length + 0;
  for (let j      = start; j < n; ++j) ++count;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
