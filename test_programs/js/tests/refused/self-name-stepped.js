const r = function self() { ++self; return typeof self; };
console.log(r());
