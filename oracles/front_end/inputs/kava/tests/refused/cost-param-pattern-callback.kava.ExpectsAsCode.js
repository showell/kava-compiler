// refused: cost: a parameter of a function at line 6 is a pattern, but a function the cost check reads (a claimed one, one its calls reach, or one written inside either) takes each parameter as a plain name, with its type, and nothing else: take it by name and destructure it in the body, `const [a, ...r] = xs` (line 6, column 22)
// Adversarial pass 13: a callback's parameter pattern `([...r])` copies
// each item, here each word's characters.
function main(words          )                                {
  let t      = 0;
  words.for_each(([...r]) => {
    ++t;
  });
  return t;
}

              
                                                          
 
print_line(`${main(["ab", "c"])}`);
