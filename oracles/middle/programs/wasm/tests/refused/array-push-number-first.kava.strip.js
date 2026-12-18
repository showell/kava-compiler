// refused: not compiled yet: `mixed` has no type kava proves: type it (`mixed: T[]`, T the type its items hold) (line 4, column 7)
// An untyped empty array given a number and then a string: the refusal
// names both kinds and claims no order.
const mixed = [];
mixed.push(1);
mixed.push("x");
console.log(`${mixed.length}`);
