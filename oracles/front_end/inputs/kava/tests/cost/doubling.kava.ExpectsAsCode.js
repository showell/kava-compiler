// A loop whose counter doubles runs log n times, so a linear pass inside
// it makes n log n, as a bottom-up merge sort's passes do (the campfire's
// painter_sort, canvas/campfire/campfire.kava). The cost runner must pass it.
function passes(xs: number[]): number                              {
  let total: number = 0;
  for (let width: i64 = 1; width < xs.length; width = width * 2) {
    for (const x of xs) total += x;
  }
  return total;
}

                
                
                                         
              
 

print_line(`${passes([1, 2, 3, 4, 5])}`);
