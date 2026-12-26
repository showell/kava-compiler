// Adversarial pass 13: an unclaimed helper copies its parameter's first
// item by a nested rest.
function h(g: string[]): i64 {
  const [[...r]] = g;
  return g.length;
}

function main(words: string[]): i64 cost linear(words.length) {
  return h(words) + words.length;
}

              
                                                 
 
print_line(`${main(["ab", "c"])}`);
