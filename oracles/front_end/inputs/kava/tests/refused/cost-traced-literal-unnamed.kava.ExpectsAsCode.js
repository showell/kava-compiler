function main(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const box: i64[] = [ys.length];
  const k = box[0];
  let c: i64 = 0;
  for (let i: i64 = 0; i < k; ++i) ++c;
  return c;
}

              
                         
 
