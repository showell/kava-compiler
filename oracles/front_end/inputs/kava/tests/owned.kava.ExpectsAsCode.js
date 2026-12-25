// Owned values at run time: an owned string built by its appends, handed
// over and given a new value; an owned `const` array lent for change, lent,
// then handed over. The static rules let all of it be, and node prints the
// same in strip and checked modes.
function push3(inout xs) {
  xs.push(3);
}

function total(lent xs) {
  let t = 0;
  for (const x of xs) t += x;
  return t;
}

function keep(own list) {
  return list.length;
}

function built(n) {
      let s = "";
  for (let i = 0; i < n; ++i) s = s + "ab";
  s += "!";
  print_line(`${s.length} ${s[0]} ${s.index_of("!")} ${"s is " + s}`);
  const t = s;
  s = "again";
  print_line(`${t.length} ${t} ${s}`);
  return s;
}

    const items = [1, 2];
push3(      items);
print_line(`${total(     items)} ${items.length}`);
print_line(`${keep(    items)}`);
print_line(`${built(3)}`);
