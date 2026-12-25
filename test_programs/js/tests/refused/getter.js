// An object literal's getter: kava reads no accessors.
const o = { get x() { return 1; } };
console.log(o.x);
