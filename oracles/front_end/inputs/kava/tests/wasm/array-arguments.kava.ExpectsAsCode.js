// Arrays passed to functions and returned, and a function that answers
// a boolean: the shapes nibble.js calls with.
function sum(items          )         {
  let t         = 0;
  for (const x of items) t = t + x;
  return t;
}
function has(items          , wanted        )          {
  for (let i      = 0; i < items.length; ++i) {
    if (items[i] === wanted) return true;
  }
  return false;
}
function filled(items          , count     )           {
  for (let i      = 0; i < count; ++i) items.push(to_number(i));
  return items;
}
function scale(items          , k        )      {
  let i      = 0;
  for (const x of items) {
    items[i] = x * k;
    ++i;
  }
  return items.length;
}
function main() {
  const places           = [1024, 256, 64, 16, 4, 1];
  print_line(`${sum(places)} ${has(places, 64) ? "has 64" : "no 64"} ${has(places, 65) ? "has 65" : "no 65"}`);
  const made           = filled([], 10);
  print_line(`${made.length} ${sum(made)} ${sum(filled(made, 3))}`);
  print_line(`${scale(places, 0.5)} ${places[0]} ${places[5]}`);
  if (has(made, 9)) print_line("found 9");
}
main();
