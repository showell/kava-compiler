# The city race

A breadth race: a day in a little simulated city (a census written as text
and parsed back, a clerk's registry lookups, a merge sort checked by the
library sort, Dijkstra over a street map kept in Maps and Sets, a sieve, a
newsletter's word counts, the evening's light count), run ROUNDS days at
SIZE 10. It came from roc-js-interpreter (its benchmark_races/city/README.md
has the history, the x86 race and the earlier audits); this folder holds
the wasm race's own record.

| here | what |
|---|---|
| `benchmark_kava_programs/city.kava` | the kava contestant (its wasm outputs under `oracles/wasm/programs/benchmark_kava_programs/`) |
| `benchmark_roc_programs/CityRace.roc`, `city_wasm.roc` | the Roc contestant (benchmark_races/README.md, "What is where") |
| `benchmark_races/wasm_race_contestants.shale` | the RACES entry (`30 10`, `300 10`, `15000 10`) and `CITY_HASHES`, the oracle |

    shale benchmark_races/run_wasm_race.shale race=city size=small    # a check
    shale benchmark_races/run_wasm_race.shale race=city size=middle   # 1,000 rounds: a provisional verdict, until the full size

**The oracle** is node over the kava program's strip, its whole output held
as a sha256 at 30, 300 and 15,000 rounds; at each, the last two lines (the
seven ledgers and midnight's report) are the ones roc-js-interpreter's
run_city_race.shale held for that count. At 1,000 rounds, the middle
size, the hash is node's alone (no old ledger held that count). Both
contestants must match it, every run. The corpus copy runs at `2 10` in scripts/wasm_programs_compare.shale.

**The full size waits on memory.** kava-wasm now frees each day's held
values (its residents, streets, closed corners, walks and sums: item 8 of
the audit), but not the plain locals of `day` (the census text and its
pieces, the district counts, the registry, the sort's places, keys and
slices, the newsletter's word counts) nor strings, so its memory still grows
with the rounds: 16 MB at 30, 128 MB at 300, 512 MB at 1,000 and 2 GB at
3,000 (the memory as node's wasm grew it, by doubling; node's peak 68 MB,
178 MB, 459 MB and 1.27 GB; measured 2026-12-17, against master's 16, 256
and 512 MB at 30, 300 and 1,000). About 430 KB a day, so 15,000 days would
pass wasm32's 4 GiB: the full size is not reachable yet. Roc frees by
reference counting (8.5 MB at 1,000 rounds). Holding `day`'s remaining
locals and freeing strings are the next steps. The middle size, 1,000
rounds (512 MB), gives a provisional verdict until then.

**The middle size still carries Roc's start-up.** Under `--no-liftoff` V8
compiles every function of a module before it runs; roc-wasm's module is
1.29 MB, about 1.5 s of compiling, kava-wasm's 79 KB. At 1,000 rounds that
start-up is still a large share of roc-wasm's time, so the middle verdict
overstates kava-wasm's lead; each verdict is reported beside the per-day
figure (the difference between the middle and small sizes' medians, over
the 970 days between them), and the full size is the honest verdict.

## A first timing, on this box (2026-12-17, not the verdict)

`run_wasm_race.shale race=city size=middle box=here` at f91b93ec, when the middle size was 300 rounds at SIZE 10, medians of 3, every run matched: under `--no-liftoff` kava-wasm 0.90 s against roc-wasm 2.77 s (spreads 21.9% and 10.8%); under node's defaults 0.87 s against 3.36 s (10.8% and 12.1%). At 30 rounds roc-wasm took 1.73 s and kava-wasm 0.19 s, so most of Roc's middle time is its start-up (V8 compiling its 1.29 MB module): past the start, a day costs about 3.9 ms in roc-wasm and 2.6 ms in kava-wasm (the per-day figure: the 300- and 30-round medians' difference over 270 days, `--no-liftoff`; one small run, so rough). The middle size is now 1,000 rounds; its timing here waited on another lane's hold of this box's timing lock and is not run. The verdict, with its per-day figure, is the prod box's (docs/RACES.md), not yet run.

## The fair-fight audit (2026-12-17)

`city.kava` against `CityRace.roc` and `city_wasm.roc`, line by line, from
the state roc-js-interpreter's audits left (its README's "The Roc
contestant", items 1 to 11, 2026-12-08: the two sides one algorithm, one
data layout and one order of work, every lookup that can miss asked with
`has` first on both sides).

**Removed: the kava program moved toward the Roc (2026-12-17).** Each was a
form kava's wasm refuses, rewritten as the Roc program already does it; the
output is node's, byte for byte, at 30 and 15,000 rounds.

1. `add`'s rest parameter became an array parameter, `add(inout c, values: string[])`, called with `[...]`: Roc's `add = |checksum, texts|` takes a list (kava's LANGUAGE.md, "Exactly N parameters").
2. `(WIDTH - 1) ** 2 * 2` became `(WIDTH - 1) * (WIDTH - 1) * 2`, as CityRace.roc computes the crow's distance.
3. `anyDoctor ||= ...` and `allAdults &&= ...` became `x = x || ...` and `x = x && ...`, as Roc's `$any_doctor = $any_doctor or ...`.
4. `merged.push(left[i++])` became `merged.push(left[i]); ++i`, as Roc's merge.
5. `const eldest = []` is typed `string[]`; `String(agrees)` is a template, `${agrees}` (Roc's `"${agrees}"`).
6. The eldest are printed through `laidOut`, as Roc's `shown_text(Items(...))`, not by `console.log` of an array.

The ledgers at 30, 300 and 15,000 rounds are the ones roc-js-interpreter held for its city.kava, so the rewrite changed no output.

**Checked the same, nothing to change:** the seeded source and every
checksum; the census's text, its split on lines and fields and its trims;
the clerk's `has` then `get` on an i64-keyed registry; the merge sort's
recursion and merge order; Dijkstra's strict scan over `distance` in
insertion order; the streets' `has`, `get`, append and set back; the
sieve built by pushes from empty; the words' `has`, `get` and `set` and the
ranking; the evening loop; the ledgers; the arguments, ROUNDS then SIZE,
read where each module runs; the output, written once (kava by
`console.log` a line, Roc as one byte list at the end; only the first day
and the finale print).

**Different, forced: disclosed.** None is the program's algorithm; each is
a runtime's representation or kava's language, and each is the cost side
named.

1. **The library sort.** `expected.sort(...)` and the words' `ranked.sort(...)` are each language's own. kava defines sort as its VM's algorithm (docs/LANGUAGE.md: the leading run, binary insertion below 64 items, else a top-down merge sort), called once a comparison with the comparator called directly; Roc's `sort_with` is Fluxsort (stable, a quicksort partition and quadsort merges, its comparator through a pointer). Both stable, both about n log2 n comparisons; on random keys kava's makes 1 to 7% more than V8's TimSort (1,278 to 1,265 at 200 items, 550 to 534 and 566 to 531 at 100; Fluxsort's own count not measured). Every comparator is total, so the orders agree.
2. **Copies the Roc doesn't make.** The merge sort's `items.slice`, `left.slice(i, ...)`, `right.slice(j, ...)` copy their items in kava's wasm; Roc's `take_first` and `drop_first` are seamless slices, O(1) (roc-js-interpreter's item 8). The census's `split` and `trim` and the newsletter's `split` make a fresh string for each piece in kava's wasm; Roc's are slices of the string (item 11). Favors Roc.
3. **Strings walked by character.** `add` and `parseNumber` walk a string with `for (const ch of value)`, which in kava's wasm makes a 1-to-4-byte string for each character; Roc walks bytes (item 7). Every string is ASCII, so the sums agree. A cost to kava.
4. **Memory: a kava-wasm gap, not forced by either language.** Roc frees each day's values by reference counting; kava's wasm frees none across the rounds (above), so it pays the memory's growth and no frees, where Roc pays its frees and no growth. Which way the cost leans is not measured. Every city verdict is provisional until kava-wasm's frees land.
5. **Maps and Sets.** kava's wasm Map and Set followed Roc's Dict (the same index, probe, growth and wyhash), keyed here by strings and i64s, so the lookups and hashes were the same work. Maps and Sets left kava on 2026-12-25 with their code (docs/LANGUAGE.md section 2.14), so city.kava is refused and this race stops until their columns bring them back. kava asks `has` then `get` where Roc asks `contains` then `get` (item 9); a corner's streets are appended in place in kava and inserted back in Roc (item 1), so Roc hashes each street's corner once more (`contains`, `get`, `insert` against kava's `has`, `get`). **Not forced:** Roc's Dict has `update` (`Dict.update(dict, key, alter)`, one find, the entry replaced in place; read in the local Roc checkout's src/build/roc/Builtin.roc, not the pin's source), which would make Roc's hashes one a street, fewer than kava's two; the port keeps `contains`, `get` and `insert` to mirror kava's lookups (roc-js-interpreter's item 1). The extra hash costs Roc. The Roc program is unchanged here, pending the maintainer's call.
6. **Integers.** kava's are i32 and i64, every overflow and every `to_i32` checked; Roc's are U64 and I64, its arithmetic checked too. `ageRefusal`'s `age < 0` test is kava's alone (Roc's age is a U64).
7. **Start-up.** Roc's module is 1.29 MB, kava's 79 KB; under `--no-liftoff` V8 compiles every function first, about 1.5 s for Roc's. The small size is nearly all start-up, the middle size (1,000 rounds) still carries it (above), and only the full size gives the honest verdict; until then each verdict is read beside the per-day figure.
8. **Residents by place, on both sides (2026-12-17).** So kava can hold each day's residents (`own const residents`, and `day(...): own Day`) and free them, nothing else may keep a resident record (LANGUAGE.md 2.10: a held value's parts are read in place, never kept). Steve's decision (12-17, Q5): change both programs the same way, mirrored and disclosed. In both, the census keeps the oldest as its place in `residents`, not the record; the clerk's registry maps an id to a place; the merge sort sorts places, lent the residents to compare them (`mergeSort(lent residents, places)`, Roc's `merge_sort(residents, places)`), and the stage reads each resident in place by its place; the check by the builtin sort sorts each resident's order key (`orderKey`, Roc's `order_key`: the district's place in DISTRICTS, written in the order of the names, then the eldest first, then the id, one number), since a kava sort callback can't reach into a held array. The same comparisons, the same O(n log n) sorts, the same output (CITY_HASHES at 30 and 1,000 rounds, both contestants). kava keeps the last day whole (`lastCity = own today`; Steve 12-17, Q3: a field's loan waits), Roc its residents, the same value. Then kava's ownership words alone, no change of algorithm: `own const streets`, `own const closed` with `connect(inout streets, lent closed, ...)`, `shortestWalks(lent streets, ...): own Walks` with its maps owned, `own const sums`, `own const walks`, `own const today`, and `litIn(lent residents, ...)`.
