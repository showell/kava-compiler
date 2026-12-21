// A program the type rules judge has its calls' counts judged by them
// alone, by each receiver's type: an i64's `toString(16)` is a number's
// conversion to a radix, no string's `toString`, whose arity is none.
const n      = 255;
print_line(n.to_string(16));
const s         = "ab";
print_line(s.to_string());
