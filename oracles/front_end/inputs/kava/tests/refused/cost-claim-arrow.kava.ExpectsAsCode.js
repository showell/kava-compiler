// A claim on an arrow function isn't enforced yet, refused by name.
const total = (xs): i64                        => {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
};

               
                    
 

print_line(`${total([1, 2])}`);
