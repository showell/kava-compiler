// A take and a hand-over inside loops whose head changes on the first pass
// (`s` is spent at the loop's entry and given a new value in the body), so
// ownership walks each body more than once: each take and move is still
// written once (two edits at one place were a crash).
function keep(    text) {
  return text.length;
}

function drain(    m, n) {
      let s = "x";
  let got = keep(    s);
  for (let i = 0; i < n; ++i) {
    const v = m.take(i);
    got += v.length;
    s = "y";
  }
  return got;
}

function nested(    m, n) {
      let s = "x";
  let got = keep(    s);
  for (let j = 0; j < 1; ++j) {
    for (let i = 0; i < n; ++i) {
      const v = m.take(i);
      got += v.length;
          let u = "z";
      got += keep(    u);
      s = "y";
    }
  }
  return got;
}

// The near miss: `s` live at entry, so each head settles on the first pass.
function settled(    m, n) {
      let s = "x";
  let got = 0;
  for (let i = 0; i < n; ++i) {
    const v = m.take(i);
    got += v.length;
    s = "y";
  }
  got += keep(    s);
  return got;
}

    const a = new Map([[0, [1]], [1, [2, 3]], [2, [4]]]);
    const b = new Map([[0, [1]], [1, [2, 3]], [2, [4]]]);
    const c = new Map([[0, [1]], [1, [2, 3]], [2, [4]]]);
print_line(`${drain(    a, 3)} ${nested(    b, 3)} ${settled(    c, 3)}`);
