// refused: type: `items[i] * k` has no known type (`items[i]` is an item read at `i`, which has no known type), and the number[]'s item is number: an index is a whole number, and a read outside the array traps: type the index `i32` where it is declared, or convert it: `toI32(...)` (line 3, column 53)
function scale(items          , k        )           {
  for (let i = 0; i < items.length; i++) items[i] = items[i] * k;
  return items;
}
print_line(`${scale([1, 2], 3)}`);
