// refused: a `cost` claim on an arrow function isn't enforced yet, so a program can't use it (line 3, column 25)
// A claim on an arrow function isn't enforced yet, refused by name.
const total = (xs)                             => {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
};

               
                                                  
 

print_line(`${total([1, 2])}`);
