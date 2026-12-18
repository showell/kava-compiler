// holds: Fibonacci numbers built up by a loop across 2^31, 2^32 and 2^53's
// neighbours: F(46) = 1836311903 (below 2^31), F(47) (past 2^31), F(48)
// (past 2^32), F(78) (below 2^53) and F(79) (past 2^53, the double rounds).
let a = 0;
let b = 1;
for (let n = 0; n <= 79; n++) {
  if (n === 46 || n === 47 || n === 48 || n === 78 || n === 79) console.log(n, a);
  const next = a + b;
  a = b;
  b = next;
}
