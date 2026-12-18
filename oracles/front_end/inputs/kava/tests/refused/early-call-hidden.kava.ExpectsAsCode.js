// refused: `f` reads `K`, which is declared at line 12; JavaScript throws if it's read before then: move the declaration above this call (line 11, column 15)
// LIE? f reads the top-level const K before it is declared; a block in f binds another K, which hides the read.
function f()         {
  {
    const K         = 1;
    print_line(`${K}`);
  }
  return K;
}

print_line(`${f()}`);
const K         = 5;
