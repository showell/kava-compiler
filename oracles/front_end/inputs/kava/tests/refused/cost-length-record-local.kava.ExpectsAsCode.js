// A local given a record's `length` is no length either, however it is
// summed: `o.length + 0` is at least 0 only when `o.length` is.
function spin(n: i64, o: { length: i64 }): i64 cost linear(n) {
  let count: i64 = 0;
  const start: i64 = o.length + 0;
  for (let j: i64 = start; j < n; ++j) ++count;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
