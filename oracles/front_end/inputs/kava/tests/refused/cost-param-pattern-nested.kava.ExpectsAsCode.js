// refused: cost: a parameter of `len` at line 5 is a pattern, but a function the cost check reads (a claimed one, one its calls reach, or one written inside either) takes each parameter as a plain name, with its type, and nothing else: take it by name and destructure it in the body, `const [a, ...r] = xs` (line 5, column 20)
// Adversarial pass 13: a function nested in the claimed one, its parameter
// a pattern `[...r]`, called on each word.
function main(words          )                                {
  function len([...r]) {
    return r.length;
  }
  let t      = 0;
  for (const w of words) { len(w); t++; }
  return t;
}

              
                                                          
 
print_line(`${main(["ab", "c"])}`);
