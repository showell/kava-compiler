// refused: `f` reads `K`, which is declared at line 9; JavaScript throws if it's read before then: move the declaration above this call (line 8, column 15)
// LIE? f reads K; a nested arrow's parameter named K hides the read.
function f()         {
  const g = (K        )         => K + 1;
  return g(1) + K;
}

print_line(`${f()}`);
const K         = 5;
