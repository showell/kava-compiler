// Adversarial pass 14: a `const` pattern's default in a loop's body runs
// each trip, as one in the head does; a nested default and a `catch`'s are
// held the same way.
function heads(words          )                                {
  let t      = 0;
  for (const w of words) {
    const [[b] = [words.length]] = [w];
    ++t;
  }
  return t;
}

               
                                  
 
print_line(`${heads(["", ""])}`);
