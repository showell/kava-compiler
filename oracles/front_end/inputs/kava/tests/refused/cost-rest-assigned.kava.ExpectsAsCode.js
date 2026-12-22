// Adversarial pass 13: a destructuring assignment `[[...r]] = words` copies
// the first word on every trip.
function main(words          )                                {
  let t      = 0;
  let r = [];
  for (const x of words) {
    [[...r]] = words;
    t += 1;
  }
  return t;
}

              
                                             
 
print_line(`${main(["ab", "c"])}`);
