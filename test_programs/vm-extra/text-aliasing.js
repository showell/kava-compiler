// holds: a text appended to while another name, an array, a Map, an object
// or a closure still holds an older version of it. Each older holder must
// read the text it was given (vm/text_value.ml's version rule; Roc's VM
// copies at every append, so its output is the plain answer).

// Two holders of one value, each appended to.
let s = "ab";
s += "c";
s += "d";
let a = s;
let b = s;
a += "1";
b += "2";
a += "!";
console.log(s, a, b);

// Every version pushed, then the text appended to again.
let grown = "";
const versions = [];
for (let i = 0; i < 6; i++) {
  grown += String.fromCharCode(97 + i);
  versions.push(grown);
}
grown += "Z";
console.log(versions.join(","), grown);

// A branch off an older version, then the original appended to.
let base = "x";
base += "y";
const branch = base + "-branch";
base += "z";
const branch2 = base + "-again";
console.log(base, branch, branch2);

// A text used as a Map key, then appended to.
let key = "k";
key += "e";
const m = new Map();
m.set(key, 1);
key += "y";
m.set(key, 2);
console.log(m.get("ke"), m.get("key"), m.size, [...m.keys()].join("|"));

// A field appended to, with an alias held outside.
const o = { s: "f" };
o.s += "g";
const held = o.s;
o.s += "h";
const items = ["p"];
items[0] += "q";
const first = items[0];
items[0] += "r";
console.log(o.s, held, items[0], first);

// A captured variable appended to by a closure, its older value held.
let log = "";
const add = (x) => { log += x; };
add("one");
const early = log;
add(",two");
add(",three");
console.log(log, early);

// A template built onto a live accumulator, the accumulator kept.
let out = "";
const snapshots = [];
for (let i = 0; i < 4; i++) {
  out = `${out}${i};`;
  snapshots.push(`${out}end`);
}
console.log(out, snapshots.join(" "));

// Self-appends, multibyte pieces and empty pieces.
let t = "é";
t += t;
t += "";
const u = "" + t;
t += "€😀";
console.log(t, u, t.includes("😀"), u === "éé", t === u);
