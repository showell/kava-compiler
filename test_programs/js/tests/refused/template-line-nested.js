// The stop of a substitution in a template nested in another's names the
// inner `${`'s line.
console.log("before");
const o = { toString: 5 };
const s = `a ${
  `x
  ${o}`
}`;
console.log(s);
