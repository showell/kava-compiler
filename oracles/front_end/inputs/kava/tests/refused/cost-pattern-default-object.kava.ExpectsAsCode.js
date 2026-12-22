// Adversarial pass 14: an object pattern's default in a loop's head runs
// on every trip whose item lacks the key.
function keyed(objs              )                               {
  let t      = 0;
  for (const { k = objs.length + objs.index_of({ j: 0 }) } of objs) ++t;
  return t;
}

               
                                          
 
print_line(`${keyed([{ j: 1 }])}`);
