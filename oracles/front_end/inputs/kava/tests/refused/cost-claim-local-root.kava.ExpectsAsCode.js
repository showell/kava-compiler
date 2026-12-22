// A claim's size comes from its function's parameters: a body's local,
// read at no entry, is refused.
function total()                     {
  const n      = 5;
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += i;
  return s;
}

               
            
 

print_line(`${total()}`);
