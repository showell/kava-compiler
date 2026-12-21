// refused: cost: `sort`'s callback at line 6 runs n log n times and `xs.index_of` at line 6 costs linear(xs.length) each time, so the callback can be quadratic times log n, not the declared linearithmic(xs.length): no class past quadratic is enforced, so take `xs.index_of` out of the callback (line 6, column 23)
// Adversarial pass 14: a sort's comparator runs n log n times, and the
// fault names it as the comparator, never as a loop.
function ranked(xs       )                                   {
  const g        = [...xs];
  g.sort((a, b) => xs.index_of(a) - xs.index_of(b));
  return g.length;
}

                
                                                             
 
print_line(`${ranked([3, 1, 2])}`);
