// Numbers whose printing has edges: -0, NaN, the infinities, the switch to
// exponents at 1e21 and below 1e-6, and sums that are not what they look.
print_line(`${-0}`);
print_line(`${0 * -1} ${-0 + 0}`);
print_line(`${0 / 0} ${NaN}`);
print_line(`${1 / 0} ${-1 / 0} ${Infinity}`);
print_line(`${1e21} ${1e20} ${123456789012345680000}`);
print_line(`${0.000001} ${0.0000001} ${1.5e-7}`);
print_line(`${0.1 + 0.2} ${0.3}`);
print_line(`${-7 % 2} ${7 % -2} ${-4 % 2} ${5.5 % 2} ${-5.5 % 2}`);
print_line(`${1 < 2 ? 10 : 20} ${NaN === NaN ? 1 : 0} ${0 === -0 ? 1 : 0}`);
print_line(`${9007199254740993 % 2} ${1e300 % 7} ${1 % 0} ${-1 % Infinity}`);
print_line(`${!0 ? 1 : 2} ${!NaN ? 3 : 4} ${!-0 ? 5 : 6}`);
