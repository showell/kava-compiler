// An owned `s` in a block shadows a plain `s`: the block's append and move are listed, the outer `const u = s` is no move.
let s = "outer";
{
  let s = "inner";
  s += "!";
  const t = s;
  console.log(`${t}`);
}
const u = s;
console.log(`${u}`);
