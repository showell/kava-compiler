// A claim's size comes from its function's parameters: a body's local,
// read at no entry, is refused.
function total(): i64 cost linear(n) {
  const n: i64 = 5;
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += i;
  return s;
}

               
            
 

print_line(`${total()}`);
