const r = function self() { self = 5; return typeof self; };
console.log(r());
