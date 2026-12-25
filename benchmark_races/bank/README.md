# The bank race

A ledger race: 500 accounts in a dictionary keyed by name ("acct-217"), a
Park-Miller generator drawing each transfer's payer, payee and amount, both
accounts looked up by name, and the money moved or a decline counted; an
audit after every 10,000th transfer walks the dictionary's keys and sums the
balances. It prints three lines: the checksum after the first 100,000
transfers beside the one computed offline, the audits and how many found
another total, and the transfers made and the checksum then. N, the
transfers, is the run's one argument. It came from roc-js-interpreter (its
benchmark_races/bank/README.md has the history, bank_race.js and the x86
races); this folder holds the wasm race's own record.

| here | what |
|---|---|
| `benchmark_kava_programs/bank.kava` | the kava contestant (its wasm outputs under `oracles/wasm/programs/benchmark_kava_programs/`) |
| `benchmark_roc_programs/bank_race_wasm.roc` | the Roc contestant: roc-js-interpreter's bank_race.roc, its definitions byte for byte, its `main!` made `race_bytes` on wasm_platform/ (benchmark_races/README.md, "What is where") |
| `benchmark_races/wasm_race_contestants.shale` | the RACES entry (`1000000`, `5000000`, `110000000`) and `BANK_FINAL_CHECKSUMS`, the oracle |

    shale benchmark_races/run_wasm_race.shale race=bank size=small    # a check
    shale benchmark_races/run_wasm_race.shale race=bank size=middle   # a few seconds a run
    shale benchmark_races/run_wasm_race.shale race=bank               # the full size, the verdict

**The oracle** is roc-js-interpreter's benchmark_races/bank/verify.js, a
second ledger (plain arrays indexed by account number, no dictionary),
run by node for each size on 2026-12-17: its three lines, the final
checksum stored by N. Both contestants must print them exactly, every run.
The corpus copy runs at 100,000 transfers in scripts/wasm_programs_compare.shale.

**The full size is roc-js-interpreter's,** 110,000,000 transfers
(bank_race.js's TRANSFERS). **Memory is flat on both sides:** neither
allocates in a transfer.

## The fair-fight audit (2026-12-17)

`bank.kava` against `bank_race.roc` (as `bank_race_wasm.roc`), line by line.
The port started from the discovery's probe (a record `Account`, functions
taking `inout`, which compiles and printed verify.js's checksum) and was
checked against the Roc.

**Removed: the kava program moved to the Roc's shape.**

1. **Both accounts looked up on every transfer.** The probe looked the payer and payee up only when their names differed; bank_race.roc's `transfers` (and bank_race.js) look both up first, then compare the names. bank.kava now does the same: two Map lookups a transfer, as Roc's two `Dict.get`s.
2. **The run's shape.** `transfers(from, to)` twice, to `min(count, CHECK_AT)` then from CHECK_AT to N, the ledger's `total`, `audits` and `unbalanced` counted as the Roc's `Ledger`, the checksum after the first part and the three lines printed at the end, as `main!` does. The probe printed one line of its own.
3. **The generator.** `next(inout random)` changes the seed and the caller reads `random.seed`, as Roc's `$random = $random.next()` then `$random.seed`; the probe's `next` answered the seed.

**Checked the same, nothing to change:** the 500 names (`"acct-" + number`
and Roc's `"acct-${number.to_str()}"`), made once and kept in a list too;
the opening balances; the seed, the multiplier, the modulus and every
draw's order (payer, payee, amount); the names compared as strings (Roc's
`==` on `Str`, kava's `!==`); `amount > balance` declines and counts;
the audit's walk of the dictionary's own keys, each looked up by name; the
checksum's walk of the names, four folds below the prime; N read where each
module runs.

**Different, forced: disclosed.** None is the program's algorithm.

1. **The account is a record, not a class** (decided 2026-12-17). bank_race.js, the original, has a class `Account` with methods and a plain object as its dictionary; kava's wasm doesn't compile classes yet, so the kava account is a record and `deposit` and `withdraw` are functions taking it `inout`, the shape of the Roc's nominal record with its methods. The dictionary is a `Map<string, Account>`, as Roc's is a `Dict(Str, Account)` (decided 2026-12-07).
2. **Changed in place, or put back: not forced, kept from the original.** kava's `withdraw` and `deposit` change the account the Map holds. bank_race.roc's answer a new account (`withdraw` as a `[Withdrew, Declined]` tag, kava's as a boolean, as bank_race.js's), and `transfers` puts each changed account back with `Dict.insert`. Roc's Dict has `update` in the pinned 0.1.0_RC1 (checked with `roc check`), so the extra hashed lookups are not forced: they are bank_race.roc's own, kept so the Roc contestant stays the original. Hashed lookups a transfer: Roc 4 when money moves (two `get`s, two `insert`s) and 3 on a decline, kava 2 either way. Also kept from the original: `account_named` copies the account record out of the Dict on every lookup, a reference count taken on its name `Str`; kava's `get` hands back the record the Map holds. Both are costs to Roc.
3. **Integers: the original's type, kept.** kava's are i64, every overflow checked (`seed * 48271` too, unless the range facts bound the field; the product is below 2^47 either way). bank_race.roc's are U64, the original's type, kept; Roc checks their overflow too, and on wasm32 its U64 multiply's check goes through `__multi3`, a 128-bit multiply helper, on every draw and every fold. Whether I64 would be cheaper for Roc here is untested.
4. **The dictionaries.** kava's wasm Map followed Roc's Dict (the same index, probe, growth and wyhash), keyed here by the same 500 strings, so a lookup hashed the same bytes on both sides. Maps left kava on 2026-12-25 with their code (docs/LANGUAGE.md section 2.14), so bank.kava is refused and this race stops until the Map column brings them back. A missing name trapped in kava's `get` and crashes Roc's `account_named`; the race never missed.
5. **A count below 100,000.** Roc crashes with its usage line; typed kava can't exit, so it prints the line and makes no transfers, and the race's check fails it. The race never gives one.
6. **Output.** kava prints each line with `console.log`; Roc answers one byte list at the end, which the host writes. Three lines, so neither costs.
7. **Start-up.** Roc's module is about 104 KB, kava's about 31 KB; the small size is mostly start-up, so only the middle and full sizes give a verdict.

## A check on this box (2026-12-17), not a verdict

Verdicts come from the prod box only (docs/RACES.md). Before the prod runs,
`run_wasm_race.shale race=bank box=here` timed the middle and full sizes
on this box (kava-compiler 4e1c3a5e before its rebase; Roc 0.1.0_RC1; node
v22.23.2; load 1.4 to 2.3 with other work beside it, steal at most
1.9%, others on core 1 at most 2.9%), a warm-up and 3 rounds each, every
run matching verify.js's lines. Medians of 3:

| size | flags | roc-wasm median (spread) | kava-wasm median (spread) |
|---|---|---|---|
| 5,000,000 transfers | `--no-liftoff` | 2.33 s (3.3%) | 1.89 s (5.9%) |
| 5,000,000 transfers | defaults | 3.37 s (33.1%) | 1.77 s (15.8%) |
| 110,000,000 transfers | `--no-liftoff` | 51.38 s (17.6%) | 37.99 s (5.2%) |
| 110,000,000 transfers | defaults | 63.49 s (11.6%) | 37.15 s (9.7%) |

Peak memory was 50 to 51 MiB for kava-wasm and 69 to 70 MiB for roc-wasm
at every size (node's own share most of each); one unpinned run each at
110,000,000 peaked at 51.8 MB (kava) and 71.6 MB (Roc). The small size on
the prod box (1,000,000 transfers, one round): roc-wasm 0.68 s and 0.73 s,
kava-wasm 0.37 s and 0.34 s (`--no-liftoff`, defaults), all matched.
