// A nested rest that binds no name, `[[...[]]]`, has no name to place its
// fault at, so the fault stands at its function and says so, never at line
// 0. Its near miss, a top-level rest with no name, is shapes.kava's unnamed_rest.
function main(words          )                                {
  const [[...[]]] = words;
  return words.length;
}

              
                                                 
 
print_line(`${main(["ab", "c"])}`);
