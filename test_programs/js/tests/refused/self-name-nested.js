const r = function self() { const inner = () => { self = 2; }; inner(); return typeof self; };
console.log(r());
