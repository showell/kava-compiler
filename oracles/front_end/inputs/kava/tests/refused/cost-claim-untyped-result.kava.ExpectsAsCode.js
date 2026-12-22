// An untyped measured parameter on a function with no result type: the
// fix names both, so typing the parameter meets no other refusal.
function total(xs)                        {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
