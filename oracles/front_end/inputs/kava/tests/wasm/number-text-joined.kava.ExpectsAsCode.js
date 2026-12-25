// A number's text on its way into a string (wasm/roc/Strings.roc's
// `number_joined`): the text is written into the runtime's one scratch
// string and copied out within the same call, so two texts made one after
// the other, a text joined to a string that already holds one, and a text
// made inside a callee called in the middle of a template must each come
// out whole, in node's order.

function label(n: number): string {
  return `#${n}`;
}

function inner(k: number): string {
  return "<" + k + ">";
}

let a: number = 12;
let b: number = -0.5;
let c: number = 1e21;
print_line(`${a}${b}`);
print_line(`${a}-${b}-${c}`);
print_line("x" + a + b);
print_line("y" + (a + b) + c);
const held: string = "h" + a;
print_line(held + b);
print_line(b + held);
print_line((held + 7) + 8.25);
print_line(`${a}:${label(b)}:${c}`);
print_line(`${inner(a)}${inner(b)}-${a + 1}`);
print_line(label(a) + label(b) + label(c));
let s: string = "s";
s += a;
s += b;
s += `${c}|${a}`;
print_line(s);
let t: number = 0;
for (let i: number = 0; i < 300; ++i) {
  const k: string = `${i}.${i * 0.5}/` + i;
  t = t + to_number(k.length);
}
print_line(`${t}`);
