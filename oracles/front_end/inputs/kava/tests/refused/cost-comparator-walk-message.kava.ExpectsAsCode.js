// Adversarial pass 14: a sort's comparator runs n log n times, and the
// fault names it as the comparator, never as a loop.
function ranked(xs       )                                   {
  const g        = [...xs];
  g.sort((a, b) => xs.index_of(a) - xs.index_of(b));
  return g.length;
}

                
                                             
 
print_line(`${ranked([3, 1, 2])}`);
