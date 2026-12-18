// refused: cost: the rest `...` at line 5 stands where the cost check prices no copy: in a function the cost check reads (a claimed one, one its calls reach, or one written inside either), a rest stands only at the top of `const [a, ...r] = name` or `for (const [a, ...r] of name)`: take the rest there, or read the items by index (line 5, column 14)
// Adversarial pass 13: an unclaimed helper copies its parameter's first
// item by a nested rest.
function h(g          )      {
  const [[...r]] = g;
  return g.length;
}

function main(words          )                                {
  return h(words) + words.length;
}

              
                                                              
 
print_line(`${main(["ab", "c"])}`);
