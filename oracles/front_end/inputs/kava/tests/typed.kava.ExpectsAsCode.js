// The scalar types proved: typed parameters, results and locals; an
// integer counter typed where it is declared (`total`, an i32, since an
// integer literal alone gives a local no type); the conversions; and a trap an integer's arithmetic makes
// past its range, which ends a checked build and which strip mode, which
// only feeds node, leaves to node's own answer (each kind: trap-*.kava).
function sumTo(n     )      {
  let total      = 0;
  for (let i      = 1; i <= n; ++i) total += i;
  return total;
}

function half(n     )      {
  return div_trunc(n, 2);
}

function mean(total        , count     )         {
  return total / to_number(count);
}

function label(word        , times     )         {
  return word + " x" + times;
}

const big      = 2147483647;
const small      = -9007199254740991;
const word         = "kava";
const yes          = sumTo(3) === 6;
print_line(`${sumTo(10)} ${half(7)} ${half(-7)} ${mean(10, 4)} ${label(word, 3)} ${yes}`);
print_line(`${sumTo(100000)}`);
