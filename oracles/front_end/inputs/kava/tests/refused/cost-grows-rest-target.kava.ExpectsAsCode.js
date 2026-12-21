// refused: cost: the rest `...` at line 10 stands where the cost check prices no copy: in a function the cost check reads (a claimed one, one its calls reach, or one written inside either), a rest stands only at the top of `const [a, ...r] = name` or `for (const [a, ...r] of name)`: take the rest there, or read the items by index (line 10, column 58)
function f(xs       )                             {
  const n0 = xs.length;
  const big        = [];
  let s      = 0; let zs = [];
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    big.push(0);
    big.push(0);
    if (i + 1 === xs.length && big.length < n0 * n0) [...zs] = big;
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
