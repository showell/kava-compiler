// A record's `length` is whatever the record holds, so a down-loop's
// floor `o.length` is no length kava knows: it may be below 0.
function spin(n     , o                 )                     {
  let count      = 0;
  for (let i      = n; i > o.length; --i) ++count;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
