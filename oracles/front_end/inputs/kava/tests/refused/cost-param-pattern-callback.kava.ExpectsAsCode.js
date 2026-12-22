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
