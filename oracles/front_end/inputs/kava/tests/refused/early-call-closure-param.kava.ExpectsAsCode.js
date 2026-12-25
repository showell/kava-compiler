// LIE? f reads K; a nested arrow's parameter named K hides the read.
function f(): number {
  const g = (K: number): number => K + 1;
  return g(1) + K;
}

print_line(`${f()}`);
const K: number = 5;
