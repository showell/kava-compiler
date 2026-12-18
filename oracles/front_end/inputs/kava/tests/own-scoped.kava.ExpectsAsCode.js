// An `own let` handed over in one function while another declares a
// `const` of the same name: `own` asks about the name it hands, not every
// name it is spelled like. The raster port (kava/lib/raster.kava)
// had `const edges` in one function and `own let edges` in another.
function count(    list) {
  return list.length;
}

function sorted() {
  const edges = [3, 1, 2];
  return edges.length;
}

function handed() {
      let edges = [1, 2];
  return count(    edges);
}

print_line(`${sorted()} ${handed()}`);
