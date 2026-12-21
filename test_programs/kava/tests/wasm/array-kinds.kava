// An array's kind in its header, as js-x86 keeps it: a literal of whole
// numbers, an empty array pushed numbers and one pushed strings (its kind
// falls to values at the first), and an empty array never pushed to.
const whole: number[] = [1, 2, 3];
whole.push(0.5);
print_line(`${whole.length} ${whole[3]}`);
const fresh: number[] = [];
print_line(`${fresh.length}`);
const texts: string[] = [];
print_line(`${texts.length}`);
texts.push("a");
texts.push("b" + texts[0]);
print_line(`${texts.length} ${texts[1]}`);
const numbers: number[] = [];
for (let i: i32 = 0; i < 5; ++i) numbers.push(to_number(i) / 2);
print_line(`${numbers.length} ${numbers[4]}`);
