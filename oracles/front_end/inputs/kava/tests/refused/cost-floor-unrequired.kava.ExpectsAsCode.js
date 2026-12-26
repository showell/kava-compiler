function tail(xs: i64[], k: i64, width: i64): i64 cost linear(xs.length) {
  let count: i64 = 0;
  const left: i64 = k % width;
  for (let j: i64 = left + 1; j < xs.length; ++j) ++count;
  return count;
}

              
                          
 

print_line(`${tail([1, 2, 3], 0, 3)}`);