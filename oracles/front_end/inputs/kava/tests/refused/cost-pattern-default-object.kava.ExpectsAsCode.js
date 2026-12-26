// Adversarial pass 14: an object pattern's default in a loop's head runs
// on every trip whose item lacks the key.
function keyed(objs: { j: i64 }[]): i64 cost linear(objs.length) {
  let t: i64 = 0;
  for (const { k = objs.length + objs.index_of({ j: 0 }) } of objs) ++t;
  return t;
}

               
                                          
 
print_line(`${keyed([{ j: 1 }])}`);
