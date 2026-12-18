// refused: `seen` is a ghost's name, and ordinary code may not declare it (line 5, column 14)
                   
function count(xs) {
                          
  for (const seen of xs) print_line(`${seen}`);
}
count([1]);
