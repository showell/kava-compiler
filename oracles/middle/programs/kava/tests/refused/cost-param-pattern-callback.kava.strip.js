// Adversarial pass 13: a callback's parameter pattern `([...r])` copies
// each item, here each word's characters.
function main(words) {
  let t = 0;
  words.forEach(([...r]) => {
    ++t;
  });
  return t;
}




console.log(`${main(["ab", "c"])}`);
