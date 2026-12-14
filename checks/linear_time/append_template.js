// A template built onto its own accumulator (Instructions.template_joined).
let out = "";
for (let i = 0; i < __N__; i++) { out = `${out}${i % 10},`; }
console.log(out.length);
