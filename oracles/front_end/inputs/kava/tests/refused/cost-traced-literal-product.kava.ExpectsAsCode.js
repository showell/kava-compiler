function main(xs: i64[]): i64                        {
  const box: i64[] = [xs.length * xs.length];
  const k = box[0];
  let c: i64 = 0;
  for (let i: i64 = 0; i < k; ++i) ++c;
  return c;
}

              
                    
 
