// An item read outside its array traps: the near miss reads the last item,
// then the read one past it stops the program.
function at(xs       , i     )      {
  return xs[i];
}
console.log(at([4, 5, 6], 2));
console.log(at([4, 5, 6], 3));
