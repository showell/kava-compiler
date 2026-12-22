// `new Map()` has a type only where a typed place gives it one.
function made()                   {
  const m = new Map();
  return m;
}
print_line(`${made().size}`);
