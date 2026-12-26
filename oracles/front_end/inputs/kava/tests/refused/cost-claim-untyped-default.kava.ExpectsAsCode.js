// A defaulted parameter is judged as any other: untyped, its claim is
// refused in every mode, counted mode's build among them, which runs no
// static cost check and so no rule of a default.
function total(xs = []) cost linear(xs.length) {
  let s = 0;
  for (let i = 0; i < xs; ++i) s += 1;
  return s;
}

               
               
 

print_line(`${total([5])}`);
