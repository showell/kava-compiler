// Adversarial pass 13: a function nested in the claimed one, its parameter
// a pattern `[...r]`, called on each word.
function main(words: string[]): i64                           {
  function len([...r]) {
    return r.length;
  }
  let t: i64 = 0;
  for (const w of words) { len(w); ++t; }
  return t;
}

              
                                             
 
print_line(`${main(["ab", "c"])}`);
