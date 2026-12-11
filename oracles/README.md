# The oracles

What roc-js-interpreter's `kava` binary prints for the parser's corpus,
which the OCaml port is held to byte for byte. Written by
`scripts/refresh_oracles.shale`; never edited by hand.

- `inputs/` mirrors roc-js-interpreter's folders. Each input is a file
  whose name ends in `.js`, and beside it is its oracle, `<input>.tree`:
  kava's `tree` mode on the input's text, the resolved tree or the first
  fault (format `kava-tree 1`, in the header of roc-js-interpreter's
  `js/roc/AstLines.roc`). The token (`.tokens`) and unresolved-tree
  (`.tree-unresolved`) oracles retired once the layer after each matched
  its own (docs/GATES.md); kava's modes for them stay.
- A `.js` input is the test file itself, copied.
- A `.kava` program gives the texts its parser reads (kava's `blanked`
  mode, format `kava-blanked 1`): `<program>.kava.ExpectsAsCode.js`, and
  `<program>.kava.ExpectsCut.js` when that text differs. A program with
  one text (no `expect` in it) is listed in `MANIFEST` as `one-text`.
- `extra/` holds this repository's own inputs, written by hand for paths
  the corpus never takes: one small `.js` per fault path of Lexer.roc
  (`lexer-*`; all the corpus's faults come from the parser), a few lexer
  rules no corpus input holds (a `\r\n` line break, a tab's column, an
  accepted `\0` escape beside the refused `\01`, a string the text's end
  cuts off beside one a newline does), and one per
  parser or class refusal the corpus never raises (`parser-*`, `class-*`),
  each beside its accepted near miss (`<name>-near-miss.js`). The refresh
  copies each to `inputs/extra/` and writes its oracle beside it, as for
  any input; each holds its fault, with its position. Two
  paths share the why "a string that never ends" (a newline or the end in
  a string, and the end straight after a backslash), so both have an input.
  The NUL-byte fault has none: kava takes the text as arguments, which
  cannot hold a NUL byte.
- `MANIFEST` names the roc-js-interpreter commit and the kava build (its
  build-cache key) that wrote them, the modules they depend on
  (`watched`, which gates.shale's freshness line reads), the source
  folders, the counts, the digest of `inputs/` and `extra/` (gate 3 checks it, so a
  hand edit here fails the gates), and each `.kava` program the reader refuses with
  its refusal (not an input, since it never reaches the parser).
- `DECLARED` lists the node kinds and tags the tree printer can print, read from their source, for `scripts/oracle_coverage.shale`.

## The middle layers' oracles (`middle/`)

The end-to-end proof for the port of kava's middle layers (docs/MIDDLE.md,
section 3): what kava writes for each KavaScript program. Written by
`scripts/refresh_middle_oracles.shale`; never edited by hand; checked by
`scripts/middle_oracles_gate.shale` (gate 3).

- `middle/programs/` mirrors roc-js-interpreter's folders: each `.kava`
  file git tracks under the corpus folders the MANIFEST's `source` lines
  name (kava/tests with its subfolders, the benchmark, playground and
  canvas programs, kava/lib, the squares race, x86/tests and wasm/tests),
  copied as `<path>`.
- Beside each, for each mode, `strip` and `checked`: `<path>.<mode>.js`,
  kava's JavaScript when it exits 0, or `<path>.<mode>.refusal`, its line
  `kava: <why> (line <n>, column <n>)` when it exits 1. kava is given the
  program's base name as its file, as kava/programs.shale gives it, so
  checked mode's messages name the file the same way.
- Beside each too, `<path>.found`: the `kava-found 1` oracle (docs/MIDDLE.md,
  section 3), the ownership rules' Found or the first refusal up to them,
  printed by `roc/FoundLines.roc` given the same file name.
- `middle/MANIFEST` names the roc-js-interpreter commit, the kava build and
  the printer's build (`found-lines`) that wrote them, the printer's git
  hash (`printer`), the counts (`programs`, `files`, per mode `-js` and
  `-refusal`, `found-found` and `found-refused` per step), the digest of
  `middle/programs/`, the watched folders and the sources.

Oracles for later layers come from small Roc apps in this repository
(`oracles/roc/`) that import roc-js-interpreter's packages by path and
print; kava's four modes above stay as they are (docs/PLAN.md).
