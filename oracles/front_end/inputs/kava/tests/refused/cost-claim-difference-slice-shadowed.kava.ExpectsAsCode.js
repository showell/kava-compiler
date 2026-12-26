function main(from: i32, to: i32, ys: i32[]): i32 requires 0 <= from && from <= to cost linear(to - from) {
  let t: i32 = 0;
  {
    const to = ys.length;
    const zs = ys.slice(from, to);
    t = to_i32(zs.length);
  }
  return t;
}

              
                          
 
