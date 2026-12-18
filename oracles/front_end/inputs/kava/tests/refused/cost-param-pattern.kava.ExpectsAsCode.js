// refused: cost: a parameter of `h` at line 4 is a pattern, but a function the cost check reads (a claimed one, one its calls reach, or one written inside either) takes each parameter as a plain name, with its type, and nothing else: take it by name and destructure it in the body, `const [a, ...r] = xs` (line 4, column 16)
// Adversarial pass 13: an unclaimed helper's parameter pattern `[...r]`
// copies what it is given, a cost the check never priced.
function h([...r]) {
  return r.length;
}

function main(xs        , ys       )                             {
  h(xs); return ys.length;
}

              
                                                             
 
print_line(`${main("ab", [3])}`);
