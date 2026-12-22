// Adversarial pass 13: a rest nested in the pattern, `[[...r]] = words`,
// copies the first word, whose size no claim names.
function main(words          )                                {
  const [[...r]] = words;
  return words.length;
}

              
                                                 
 
print_line(`${main(["ab", "c"])}`);
