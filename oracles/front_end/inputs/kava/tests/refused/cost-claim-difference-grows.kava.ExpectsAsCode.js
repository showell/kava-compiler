function main(xs: i32[], from: i32): i32                                                                       {
  let t: i32 = 0;
  for (let i = from; i < xs.length; ++i) {
    ++t;
    xs.push(1);
  }
  return t;
}

              
                       
 
