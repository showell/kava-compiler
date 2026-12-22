const r = function self() { ({ self } = { self: 1 }); return typeof self; };
console.log(r());
