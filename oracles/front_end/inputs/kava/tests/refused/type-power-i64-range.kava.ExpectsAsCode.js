// refused: type: `9007199254740993` is out of i64's range, from -9007199254740991 to 9007199254740991: no integer type holds it (line 5, column 15)
// A literal past an i64's range beside an i64, quoted as written, not
// as the double it rounds to.
const x      = 3;
print_line(`${x ** 9007199254740993}`);
