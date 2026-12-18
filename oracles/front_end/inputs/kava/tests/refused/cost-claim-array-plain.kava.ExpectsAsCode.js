// refused: cost: the claim measures `xs`, but `xs` is i64[], which a size would read as a number made from its items: claim its length, `xs.length` (line 4, column 32)
// A claim measures an array by its length: `xs` by itself would be read
// as a number made from its items.
function total(xs       )                      {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

               
                                                  
 

print_line(`${total([1, 2])}`);
