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
