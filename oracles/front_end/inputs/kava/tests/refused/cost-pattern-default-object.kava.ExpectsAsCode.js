// refused: defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a` (line 6, column 16)
// Adversarial pass 14: an object pattern's default in a loop's head runs
// on every trip whose item lacks the key.
function keyed(objs              )                               {
  let t      = 0;
  for (const { k = objs.length + objs.index_of({ j: 0 }) } of objs) ++t;
  return t;
}

               
                                                       
 
print_line(`${keyed([{ j: 1 }])}`);
