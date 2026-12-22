// Adversarial pass 13: an object pattern's `{ 0: [...r] }` copies words[0].
function main(words          )                                {
  const { 0: [...r] } = words;
  return words.length;
}

              
                                                 
 
print_line(`${main(["ab", "c"])}`);
