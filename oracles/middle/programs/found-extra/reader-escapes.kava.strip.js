// The reader's printed texts carry every escape of `kava-reader 1`: the `requires` clause below holds, in its string, a raw tab, a two-byte character (bytes above 127), a raw 0x01 and a raw 0x7F, and in its template a raw line break and a raw carriage return. The clause's text and code, and checked mode's guard, copy those bytes. The append below gives the Found its item, as every program here has one.
function label(s)

 {
  return s;
}
console.log("label");
let said = "";
said += "label";
console.log(said);
