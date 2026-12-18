// refused: cost: the rest `...` at line 4 stands where the cost check prices no copy: in a function the cost check reads (a claimed one, one its calls reach, or one written inside either), a rest stands only at the top of `const [a, ...r] = name` or `for (const [a, ...r] of name)`: take the rest there, or read the items by index (line 4, column 18)
// Adversarial pass 13: an object pattern's `{ 0: [...r] }` copies words[0].
function main(words          )                                {
  const { 0: [...r] } = words;
  return words.length;
}

              
                                                              
 
print_line(`${main(["ab", "c"])}`);
