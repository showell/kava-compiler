// refused: cost: the claim measures `s`, but `s` is string, which a size would read as a number made from its items: claim its length, `s.length` (line 3, column 32)
// A claim measures a string by its length, never by itself.
function total(s        )                     {
  let t      = 0;
  for (let i      = 0; i < s.length; ++i) t += 1;
  return t;
}

               
                         
 

print_line(`${total("ab")}`);
