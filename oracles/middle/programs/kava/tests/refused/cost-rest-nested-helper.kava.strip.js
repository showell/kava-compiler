// Adversarial pass 13: an unclaimed helper copies its parameter's first
// item by a nested rest.
function h(g) {
  const [[...r]] = g;
  return g.length;
}

function main(words) {
  return h(words) + words.length;
}




console.log(`${main(["ab", "c"])}`);
