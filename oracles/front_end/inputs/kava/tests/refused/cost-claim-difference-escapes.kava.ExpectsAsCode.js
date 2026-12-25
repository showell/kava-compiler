let STASH: i32[][] = [];
function main(xs: i32[], from: i32): i32                                                                       {
  STASH.push(xs);
  let t: i32 = 0;
  for (let i = from; i < xs.length; ++i) ++t;
  return t;
}

              
                       
 
