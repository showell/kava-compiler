// Index reads of arrays of scalars: each read's type is the item type, and a
// read outside the array traps (LANGUAGE.md, "Index reads"). The campfire
// port's `pts[3 * i + k]` motivated them (canvas/campfire/FRICTION.md).
function scale(items          , k        )           {
  for (let i      = 0; i < items.length; ++i) items[i] = items[i] * k;
  return items;
}
function both(flags           )          {
  return flags[0] && flags[1];
}
function corner(pts       , i     , k     )      {
  return pts[3 * i + k] + 1;
}
function word(words          , at     )         {
  return words[at].to_upper_case();
}
const big        = [9007199254740990, 2];
const total      = big[0] - big[1] + big[1];
print_line(scale([1, 2], 3).join(","));
print_line(`${both([true, false])} ${both([true, true])}`);
print_line(`${corner([1, 2, 3, 4, 5, 6], 1, 2)}`);
print_line(`${word(["a", "bc"], 1)} ${total}`);
// A record of fixed fields is read by index too (queens.kava's turns).
                                       
const TURNS         = [{ name: "same", rot: 0 }, { name: "quarter", rot: 1 }];
const k      = 1;
print_line(`${TURNS[k].name} ${TURNS[k].rot + 1}`);
