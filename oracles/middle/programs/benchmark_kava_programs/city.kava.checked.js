// city.kava: benchmark_races/city/city.js in typed Kava, the city race's compiled
// contestant, ported by refusal (benchmark_races/city/README.md, "Porting by refusal").
// city.js's own header follows.
// The city race: the playground's all_features_city_day.kava (js/tests/54-big-daddy.js until 2026-12-07), "a day in a little simulated
// city", made into fixed work. The day is the original's six stages in a
// function, run ROUNDS times, each round with a seed of its own, so no two
// rounds build the same city. The first round talks: it prints what the
// original prints, stage by stage. The rest are silent, so printing stays out
// of the timed work. Each stage's checksum is folded into a ledger of its
// own across the rounds; the evening's timers run once, after the last round,
// and end by printing every ledger and the ledgers combined.
// SIZE scales one city: the residents, the street map, the sieve and the
// newsletter all grow with it. ROUNDS is the number of days. Both are the
// full size's; a run gives its own as arguments, `node city.js
// ROUNDS SIZE`, as benchmark_races/run_city_race.shale gives them to every contestant, so no
// compiler knows them before the run. With none, the run is the full size.
const SIZE = 10; if (!($kava_is_i32(SIZE))) $kava_fail("kava: type SIZE: i32 failed (city.kava, line 17)");
const ROUNDS = 15000; if (!($kava_is_i32(ROUNDS))) $kava_fail("kava: type ROUNDS: i32 failed (city.kava, line 18)");
const rounds = process.argv.length > 2 ? $kava_to_i32(Number($kava_item(process.argv, (2), "`[]`", "city.kava, line 19, column 72")), "city.kava, line 19, column 47") : ROUNDS; if (!($kava_is_i32(rounds))) $kava_fail("kava: type rounds: i32 failed (city.kava, line 19)");
const size = process.argv.length > 3 ? $kava_to_i32(Number($kava_item(process.argv, (3), "`[]`", "city.kava, line 20, column 70")), "city.kava, line 20, column 45") : SIZE; if (!($kava_is_i32(size))) $kava_fail("kava: type size: i32 failed (city.kava, line 20)");

// ── Two tools every stage uses: a seeded random source and a checksum ──

// The same seed gives the same city on every run, in every engine. A
// source is a record, `{ state }`, its state the number it last made, and
// `draw` the next number below `n`.


function draw(random, n) {
  random.state = $kava_rem_i32(($kava_i32($kava_i32(random.state * 75, "`*`", "city.kava, line 30, column 32") + 74, "`+`", "city.kava, line 30, column 37")) , 65537, "`%`", "city.kava, line 30, column 43");
  { const result = $kava_rem_i64(random.state , n, "`%`", "city.kava, line 31, column 23"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (city.kava, line 29)"); return result; }
}

// A running hash of every text a stage adds to it: a record, `{ sum }`,
// seeded with 7, and `add` its texts' characters, in order.


function add(checksum, ...values) {
  for (const value of values) {
    for (const ch of value) checksum.sum = $kava_rem_i32(($kava_i32($kava_i32(checksum.sum * 31, "`*`", "city.kava, line 40, column 58") + $kava_to_i32(ch.charCodeAt(0), "city.kava, line 40, column 65"), "`+`", "city.kava, line 40, column 63")) , 1000003, "`%`", "city.kava, line 40, column 90");
  }
}

const FIRST = ["ada", "bo", "cy", "dee", "eli", "fay", "gus", "hal", "ivy", "jo"]; if (!((Array.isArray(FIRST) && FIRST.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type FIRST: string[] failed (city.kava, line 44)");
const LAST = ["stone", "brook", "hill", "marsh", "wood"]; if (!((Array.isArray(LAST) && LAST.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type LAST: string[] failed (city.kava, line 45)");
const DISTRICTS = ["harbor", "market", "old town", "uplands"]; if (!((Array.isArray(DISTRICTS) && DISTRICTS.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type DISTRICTS: string[] failed (city.kava, line 46)");
const JOBS = ["baker", "nurse", "doctor", "teacher", "smith", "clerk", "none"]; if (!((Array.isArray(JOBS) && JOBS.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type JOBS: string[] failed (city.kava, line 47)");
const NEWS = [
  "The market opens early, and the bakers sell bread by the harbor.",
  "A doctor and a nurse walk the uplands; the old town sleeps.",
  "Teachers say the smith fixed the bell, and the bell rings again!",
]; if (!((Array.isArray(NEWS) && NEWS.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type NEWS: string[] failed (city.kava, line 48)");
const STAGES = ["census", "clerk", "sort", "streets", "sieve", "words", "evening"]; if (!((Array.isArray(STAGES) && STAGES.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type STAGES: string[] failed (city.kava, line 53)");
// The marks the newsletter's words lose before they are counted.
const MARKS = [",", ".", ";", "!"]; if (!((Array.isArray(MARKS) && MARKS.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type MARKS: string[] failed (city.kava, line 55)");

// The subset has no parseInt, so digits are read one at a time.
function parseNumber(text) {
  let n = 0; if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (city.kava, line 59)");
  for (const digit of text) n = $kava_i32($kava_i32(n * 10, "`*`", "city.kava, line 60, column 35") + ($kava_i32($kava_to_i32(digit.charCodeAt(0), "city.kava, line 60, column 43") - 48, "`-`", "city.kava, line 60, column 70")), "`+`", "city.kava, line 60, column 40");
  { const result = n; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (city.kava, line 58)"); return result; }
}

function byDistrictThenAge(a, b) {
  if (a.district !== b.district) { const result = a.district < b.district ? -1 : 1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (city.kava, line 64)"); return result; }
  if (a.age !== b.age) { const result = $kava_i32(b.age - a.age, "`-`", "city.kava, line 66, column 37"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (city.kava, line 64)"); return result; }
  { const result = $kava_i64(a.id - b.id, "`-`", "city.kava, line 67, column 15"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (city.kava, line 64)"); return result; }
}

function mergeSort(items) {
  if (items.length <= 1) { const result = items; if (!((Array.isArray(result) && result.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type result: Resident[] failed (city.kava, line 70)"); return result; }
  const middle = $kava_div_i64(items.length, 2, "`divTrunc`", "city.kava, line 72, column 18");
  const left = mergeSort(items.slice(0, middle));
  const right = mergeSort(items.slice(middle, items.length));
  const merged = []; if (!((Array.isArray(merged) && merged.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type merged: Resident[] failed (city.kava, line 75)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (city.kava, line 76)");
  let j = 0; if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (city.kava, line 77)");
  while (i < left.length && j < right.length) {
    if (byDistrictThenAge($kava_item(left, (i), "`[]`", "city.kava, line 79, column 31"), $kava_item(right, (j), "`[]`", "city.kava, line 79, column 41")) <= 0) merged.push($kava_item(left, ((i = $kava_i64(i + 1, "`++`", "city.kava, line 79, column 70"), i - 1)), "`[]`", "city.kava, line 79, column 68"));
    else merged.push($kava_item(right, ((j = $kava_i64(j + 1, "`++`", "city.kava, line 80, column 29"), j - 1)), "`[]`", "city.kava, line 80, column 27"));
  }
  { const result = [...merged, ...left.slice(i, left.length), ...right.slice(j, right.length)]; if (!((Array.isArray(result) && result.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type result: Resident[] failed (city.kava, line 70)"); return result; }
}

// node's layout of a value's parts inside `open` and `close`, as
// console.log writes them `depth` columns in: on one line when they fit its
// 80 columns, else a part a line, indented two more. (node also groups an
// array of more than six items, and keeps only three levels on one line;
// nothing the race prints is either.) The census prints its object by it.
function laidOut(parts, open, close, depth) {
  const count = parts.length;
  const start = $kava_i64($kava_i64($kava_i64(count + depth, "`+`", "city.kava, line 92, column 23") + open.length, "`+`", "city.kava, line 92, column 31") + 10, "`+`", "city.kava, line 92, column 45");
  let total = $kava_i64(count + start, "`+`", "city.kava, line 93, column 21");
  for (const part of parts) total = $kava_i64(total + ( part.length), "`+=`", "city.kava, line 94, column 35");
  const joined = parts.join(", ");
  if ($kava_i64($kava_i64(count + start, "`+`", "city.kava, line 96, column 13") + count, "`+`", "city.kava, line 96, column 21") <= 80 && total <= 80 && !joined.includes("\n")) { const result = `${open} ${joined} ${close}`; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 90)"); return result; }
  const indentation = `\n${" ".repeat(depth)}`;
  { const result = `${open}${indentation}  ${parts.join(`,${indentation}  `)}${indentation}${close}`; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 90)"); return result; }
}

// Each home turns its lights on at an hour of its own, from 18:00 to 23:00.
function litIn(residents, hour) {
  let lit = 0; if (!($kava_is_i32(lit))) $kava_fail("kava: type lit: i32 failed (city.kava, line 103)");
  for (const r of residents) if ($kava_i32(18 + ($kava_rem_i32(r.house , 6, "`%`", "city.kava, line 104, column 48")), "`+`", "city.kava, line 104, column 37") <= hour) (lit = $kava_i32(lit + 1, "`++`", "city.kava, line 104, column 65"), lit - 1);
  { const result = lit; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (city.kava, line 102)"); return result; }
}

function sectorOf(job) {
  switch (job) {
    case "nurse":
    case "doctor":
      { const result = "health"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 108)"); return result; }
    case "baker":
    case "smith":
      { const result = "trade"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 108)"); return result; }
    default:
      { const result = "other"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 108)"); return result; }
    case "teacher":
      { const result = "schools"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 108)"); return result; }
  }
{ const result = undefined; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 108)"); } }

// Health workers get both perks, teachers the second.
function perksOf(sector) {
  let perks = 0; if (!($kava_is_i32(perks))) $kava_fail("kava: type perks: i32 failed (city.kava, line 125)");
  switch (sector) {
    case "health":
      perks = $kava_i32(perks + ( 2), "`+=`", "city.kava, line 128, column 13");
    case "schools":
      perks = $kava_i32(perks + ( 1), "`+=`", "city.kava, line 130, column 13");
      break;
    default:
      perks = 0;
  }
  { const result = perks; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (city.kava, line 124)"); return result; }
}

// Why no one can be `age`, or "" when someone can.
function ageRefusal(age) {
  if (age < 0 || age > 130) { const result = `no one is ${age}`; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 139)"); return result; }
  { const result = ""; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 139)"); return result; }
}

// A street corner's name.
function corner(x, y) {
  { const result = `${x},${y}`; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (city.kava, line 145)"); return result; }
}

// The streets with a street both ways between corners `a` and `b`, unless
// either is closed. The streets and the closed corners are arguments, as
// CityRace.roc's `linked_streets` takes them.
function connect(streets, closed, a, b, length) {
  if (closed.has(a) || closed.has(b)) return;
  const ways = [{ from: a, to: b }, { from: b, to: a }]; if (!((Array.isArray(ways) && ways.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["from", "to"]) && typeof $kava_item_1.from === "string" && typeof $kava_item_1.to === "string"))))) $kava_fail("kava: type ways: Way[] failed (city.kava, line 154)");
  for (const way of ways) {
    if (!streets.has(way.from)) streets.set(way.from, []);
    $kava_held(streets.get(way.from), "`get`", "city.kava, line 157, column 13").push({ to: way.to, length });
  }
}

// Dijkstra's algorithm from `start`, picking the nearest open corner by a
// scan, the streets an argument, as CityRace.roc's `shortest_walks`.
function shortestWalks(streets, start) {
  const distance = new Map(); if (!((distance instanceof Map && Array.from(distance).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i64($kava_value_1))))) $kava_fail("kava: type distance: Map<string, i64> failed (city.kava, line 164)");
  distance.set(start, 0);
  const previous = new Map(); if (!((previous instanceof Map && Array.from(previous).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && typeof $kava_value_1 === "string")))) $kava_fail("kava: type previous: Map<string, string> failed (city.kava, line 166)");
  const done = new Set(); if (!((done instanceof Set && Array.from(done).every(($kava_member_1) => typeof $kava_member_1 === "string")))) $kava_fail("kava: type done: Set<string> failed (city.kava, line 167)");
  while (true) {
    let nearest = "";
    for (const [place, d] of distance) {
      if (!done.has(place) && (nearest === "" || d < $kava_held(distance.get(nearest), "`get`", "city.kava, line 171, column 63"))) nearest = place;
    }
    if (nearest === "") break;
    done.add(nearest);
    if (!streets.has(nearest)) continue;
    for (const street of $kava_held(streets.get(nearest), "`get`", "city.kava, line 176, column 34")) {
      const through = $kava_i64($kava_held(distance.get(nearest), "`get`", "city.kava, line 177, column 32") + street.length, "`+`", "city.kava, line 177, column 45");
      if (!distance.has(street.to) || through < $kava_held(distance.get(street.to), "`get`", "city.kava, line 178, column 58")) {
        distance.set(street.to, through);
        previous.set(street.to, nearest);
      }
    }
  }
  { const result = { distance, previous }; if (!(($kava_is_record(result, ["distance", "previous"]) && (result.distance instanceof Map && Array.from(result.distance).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i64($kava_value_1))) && (result.previous instanceof Map && Array.from(result.previous).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && typeof $kava_value_1 === "string"))))) $kava_fail("kava: type result: Walks failed (city.kava, line 163)"); return result; }
}

// One day in the city: the six stages and the evening's count. It gives the
// checksum after each stage, in STAGES' order, and the residents, for the
// timers after the last day. When `talk` is true it prints what
// 54-big-daddy.js prints.
// A district's people in the census and their ages summed.


// Dijkstra's answer: each corner's distance from the start, and the corner
// before it on the shortest walk.


// A way out of a corner: the corner it reaches and the street's length.


// A street both ways: from one corner to the other.


// A word of the newsletter and how often it was used.




// A day's checksums, a stage's each, and its residents.


function day(seed, talk) {
  const random = { state: seed }; if (!(($kava_is_record(random, ["state"]) && $kava_is_i32(random.state)))) $kava_fail("kava: type random: Random failed (city.kava, line 213)");
  const checksum = { sum: 7 }; if (!(($kava_is_record(checksum, ["sum"]) && $kava_is_i32(checksum.sum)))) $kava_fail("kava: type checksum: Checksum failed (city.kava, line 214)");
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type sums: i32[] failed (city.kava, line 215)");

  // ── Stage 1: the census, written as text and read back ──

  let censusText = "";
  for (let i = 0; i < $kava_i32(size * 20, "`*`", "city.kava, line 220, column 33"); (i = $kava_i32(i + 1, "`++`", "city.kava, line 220, column 40"), i - 1)) {
    const name = `${$kava_item(FIRST, (draw(random, FIRST.length)), "`[]`", "city.kava, line 221, column 26")} ${$kava_item(LAST, (draw(random, LAST.length)), "`[]`", "city.kava, line 221, column 68")}`;
    const district = $kava_item(DISTRICTS, (draw(random, DISTRICTS.length)), "`[]`", "city.kava, line 222, column 31");
    const job = $kava_item(JOBS, (draw(random, JOBS.length)), "`[]`", "city.kava, line 223, column 21");
    // A resident with no job leaves the last field out.
    const fields = [name, district, String($kava_i64(18 + draw(random, 70), "`+`", "city.kava, line 225, column 57")), String($kava_i64(1 + draw(random, $kava_i32(size * 300, "`*`", "city.kava, line 225, column 119")), "`+`", "city.kava, line 225, column 93"))]; if (!((Array.isArray(fields) && fields.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type fields: string[] failed (city.kava, line 225)");
    if (job !== "none") fields.push(job);
    censusText += `  ${fields.join(" ; ")}\n`;
  }

  const residents = []; if (!((Array.isArray(residents) && residents.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type residents: Resident[] failed (city.kava, line 230)");
  for (const line of censusText.split("\n")) {
    if (line.trim() === "") continue;
    const fields = []; if (!((Array.isArray(fields) && fields.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type fields: string[] failed (city.kava, line 233)");
    for (const field of line.split(";")) fields.push(field.trim());
    // A resident with no job has four fields, and is retired.
    const job = fields.length > 4 ? $kava_item(fields, (4), "`[]`", "city.kava, line 236, column 43") : "retired";
    residents.push({ id: residents.length, name: $kava_item(fields, (0), "`[]`", "city.kava, line 237, column 56"), district: $kava_item(fields, (1), "`[]`", "city.kava, line 237, column 77"), age: parseNumber($kava_item(fields, (2), "`[]`", "city.kava, line 237, column 105")), house: parseNumber($kava_item(fields, (3), "`[]`", "city.kava, line 237, column 136")), job });
  }

  const sectors = new Map(); if (!((sectors instanceof Map && Array.from(sectors).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i32($kava_value_1))))) $kava_fail("kava: type sectors: Map<string, i32> failed (city.kava, line 240)");
  for (const resident of residents) {
    const sector = sectorOf(resident.job);
    sectors.set(sector, $kava_i32((sectors.has(sector) ? $kava_held(sectors.get(sector), "`get`", "city.kava, line 243, column 56") : 0) + 1, "`+`", "city.kava, line 243, column 73"));
  }

  const byDistrict = new Map(); if (!((byDistrict instanceof Map && Array.from(byDistrict).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && ($kava_is_record($kava_value_1, ["people", "totalAge"]) && $kava_is_i32($kava_value_1.people) && $kava_is_i32($kava_value_1.totalAge)))))) $kava_fail("kava: type byDistrict: Map<string, DistrictCount> failed (city.kava, line 246)");
  // The census's running facts, in locals, as CityRace.roc keeps them: the
  // oldest is the first to begin with.
  let oldest = $kava_item(residents, (0), "`[]`", "city.kava, line 249, column 35"); if (!(($kava_is_record(oldest, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64(oldest.id) && typeof oldest.name === "string" && typeof oldest.district === "string" && $kava_is_i32(oldest.age) && $kava_is_i32(oldest.house) && typeof oldest.job === "string"))) $kava_fail("kava: type oldest: Resident failed (city.kava, line 249)");
  let anyDoctor = false; if (!(typeof anyDoctor === "boolean")) $kava_fail("kava: type anyDoctor: boolean failed (city.kava, line 250)");
  let allAdults = true; if (!(typeof allAdults === "boolean")) $kava_fail("kava: type allAdults: boolean failed (city.kava, line 251)");
  let perks = 0; if (!($kava_is_i32(perks))) $kava_fail("kava: type perks: i32 failed (city.kava, line 252)");
  for (const person of residents) {
    const district = person.district;
    const age = person.age;
    const entry = byDistrict.has(district) ? $kava_held(byDistrict.get(district), "`get`", "city.kava, line 256, column 72") : { people: 0, totalAge: 0 }; if (!(($kava_is_record(entry, ["people", "totalAge"]) && $kava_is_i32(entry.people) && $kava_is_i32(entry.totalAge)))) $kava_fail("kava: type entry: DistrictCount failed (city.kava, line 256)");
    (entry.people = $kava_i32(entry.people + 1, "`++`", "city.kava, line 257, column 17"), entry.people - 1);
    entry.totalAge = $kava_i32(entry.totalAge + ( age), "`+=`", "city.kava, line 258, column 20");
    byDistrict.set(district, entry);

    if (age > oldest.age) oldest = person;
    anyDoctor ||= person.job === "doctor";
    allAdults &&= age >= 18;
    perks = $kava_i32(perks + ( perksOf(sectorOf(person.job))), "`+=`", "city.kava, line 264, column 11");
  }

  for (const [district, count] of byDistrict) add(checksum, district, String(count.people), String(count.totalAge));
  for (const [sector, count] of sectors.entries()) add(checksum, sector, String(count));
  sums.push(checksum.sum);
  if (talk) {
    console.log(`census: ${residents.length} residents in ${byDistrict.size} districts, checksum ${checksum.sum}`);
    const oldestParts = [`id: ${oldest.id}`, `name: '${oldest.name}'`, `district: '${oldest.district}'`, `age: ${oldest.age}`, `house: ${oldest.house}`, `job: '${oldest.job}'`, `sector: '${sectorOf(oldest.job)}'`]; if (!((Array.isArray(oldestParts) && oldestParts.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type oldestParts: string[] failed (city.kava, line 272)");
    const sectorParts = []; if (!((Array.isArray(sectorParts) && sectorParts.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type sectorParts: string[] failed (city.kava, line 273)");
    for (const [sector, count] of sectors) sectorParts.push(`'${sector}' => ${count}`);
    const flagParts = [`${anyDoctor}`, `${allAdults}`, `${perks}`]; if (!((Array.isArray(flagParts) && flagParts.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type flagParts: string[] failed (city.kava, line 275)");
    const shown = [`oldest: ${laidOut(oldestParts, "{", "}", 2)}`, `sectors: ${laidOut(sectorParts, `Map(${sectors.size}) {`, "}", 2)}`, `flags: ${laidOut(flagParts, "[", "]", 2)}`]; if (!((Array.isArray(shown) && shown.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type shown: string[] failed (city.kava, line 276)");
    console.log(laidOut(shown, "{", "}", 0));
  }

  // ── Stage 2: the clerk's office, where lookups can miss ──

  const registry = new Map(); if (!((registry instanceof Map && Array.from(registry).every(([$kava_key_1, $kava_value_1]) => $kava_is_i64($kava_key_1) && ($kava_is_record($kava_value_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_value_1.id) && typeof $kava_value_1.name === "string" && typeof $kava_value_1.district === "string" && $kava_is_i32($kava_value_1.age) && $kava_is_i32($kava_value_1.house) && typeof $kava_value_1.job === "string"))))) $kava_fail("kava: type registry: Map<i64, Resident> failed (city.kava, line 282)");
  for (const r of residents) registry.set(r.id, r);

  let lookups = 0; if (!($kava_is_i32(lookups))) $kava_fail("kava: type lookups: i32 failed (city.kava, line 285)");
  let missing = 0; if (!($kava_is_i32(missing))) $kava_fail("kava: type missing: i32 failed (city.kava, line 286)");
  const ids = [3, -1, residents.length, 7]; if (!((Array.isArray(ids) && ids.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ids: i64[] failed (city.kava, line 287)");
  for (const id of ids) {
    (lookups = $kava_i32(lookups + 1, "`++`", "city.kava, line 289, column 12"), lookups - 1);
    if (registry.has(id)) add(checksum, $kava_held(registry.get(id), "`get`", "city.kava, line 290, column 56").name);
    else (missing = $kava_i32(missing + 1, "`++`", "city.kava, line 291, column 17"), missing - 1);
  }
  const refused = ageRefusal($kava_i32(oldest.age + 100, "`+`", "city.kava, line 293, column 41"));
  add(checksum, String(lookups), String(missing), refused);
  sums.push(checksum.sum);
  if (talk) console.log(`clerk: ${lookups} lookups, ${missing} missing, ${refused}, checksum ${checksum.sum}`);

  // ── Stage 3: the residents in order, by merge sort, checked by sort ──

  const ordered = mergeSort(residents);
  const expected = [...residents]; if (!((Array.isArray(expected) && expected.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type expected: Resident[] failed (city.kava, line 301)");
  expected.sort((a, b) => $kava_edge_byDistrictThenAge(byDistrictThenAge)(a, b));
  // The ids are unique, so the same ids in the same places are the same order.
  let agrees = true; if (!(typeof agrees === "boolean")) $kava_fail("kava: type agrees: boolean failed (city.kava, line 304)");
  for (let k = 0; k < ordered.length; (k = $kava_i64(k + 1, "`++`", "city.kava, line 305, column 45"), k - 1)) if ($kava_item(ordered, (k), "`[]`", "city.kava, line 305, column 60").id !== $kava_item(expected, (k), "`[]`", "city.kava, line 305, column 79").id) agrees = false;
  for (let k = 0; k < ordered.length; k = $kava_i64(k + ( 25), "`+=`", "city.kava, line 306, column 46")) add(checksum, String($kava_item(ordered, (k), "`[]`", "city.kava, line 306, column 87").id));
  const eldest = [];
  for (const d of DISTRICTS) {
    let name = "nobody";
    for (const r of ordered) {
      if (r.district === d) {
        name = r.name;
        break;
      }
    }
    eldest.push(name);
  }
  add(checksum, String(agrees));
  sums.push(checksum.sum);
  if (talk) {
    console.log(`sort: ${ordered.length} sorted, agrees with sort: ${agrees}, checksum ${checksum.sum}`);
    console.log("eldest by district:", eldest);
  }

  // ── Stage 4: the shortest walk from city hall to each district ──

  const WIDTH = $kava_i32(4 + $kava_to_i32(Math.floor(size / 2), "city.kava, line 327, column 26"), "`+`", "city.kava, line 327, column 24"); if (!($kava_is_i32(WIDTH))) $kava_fail("kava: type WIDTH: i32 failed (city.kava, line 327)");
  const streets = new Map(); if (!((streets instanceof Map && Array.from(streets).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && (Array.isArray($kava_value_1) && $kava_value_1.every(($kava_item_2) => ($kava_is_record($kava_item_2, ["to", "length"]) && typeof $kava_item_2.to === "string" && $kava_is_i64($kava_item_2.length)))))))) $kava_fail("kava: type streets: Map<string, Street[]> failed (city.kava, line 328)");
  const closed = new Set(); if (!((closed instanceof Set && Array.from(closed).every(($kava_member_1) => typeof $kava_member_1 === "string")))) $kava_fail("kava: type closed: Set<string> failed (city.kava, line 329)");
  for (let y = 0; y < WIDTH; (y = $kava_i32(y + 1, "`++`", "city.kava, line 330, column 36"), y - 1)) {
    for (let x = 0; x < WIDTH; (x = $kava_i32(x + 1, "`++`", "city.kava, line 331, column 38"), x - 1)) {
      if ($kava_rem_i32(($kava_i32(x + y, "`+`", "city.kava, line 332, column 14")) , 2, "`%`", "city.kava, line 332, column 19") === 1 && draw(random, 9) === 0) closed.add(corner(x, y));
    }
  }
  closed.delete(corner(0, 0));

  for (let y = 0; y < WIDTH; (y = $kava_i32(y + 1, "`++`", "city.kava, line 337, column 36"), y - 1)) {
    for (let x = 0; x < WIDTH; (x = $kava_i32(x + 1, "`++`", "city.kava, line 338, column 38"), x - 1)) {
      const here = corner(x, y);
      if ($kava_i32(x + 1, "`+`", "city.kava, line 340, column 13") < WIDTH) connect(streets, closed, here, corner($kava_i32(x + 1, "`+`", "city.kava, line 340, column 66"), y), $kava_i64(1 + draw(random, 5), "`+`", "city.kava, line 340, column 77"));
      if ($kava_i32(y + 1, "`+`", "city.kava, line 341, column 13") < WIDTH) connect(streets, closed, here, corner(x, $kava_i32(y + 1, "`+`", "city.kava, line 341, column 69")), $kava_i64(1 + draw(random, 5), "`+`", "city.kava, line 341, column 77"));
    }
  }

  const walks = shortestWalks(streets, corner(0, 0)); if (!(($kava_is_record(walks, ["distance", "previous"]) && (walks.distance instanceof Map && Array.from(walks.distance).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i64($kava_value_1))) && (walks.previous instanceof Map && Array.from(walks.previous).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && typeof $kava_value_1 === "string"))))) $kava_fail("kava: type walks: Walks failed (city.kava, line 345)");

  // The first closed corner, in reading order.
  let firstClosed = "none";
  search: for (let y = 0; y < WIDTH; (y = $kava_i32(y + 1, "`++`", "city.kava, line 349, column 44"), y - 1)) {
    for (let x = 0; x < WIDTH; (x = $kava_i32(x + 1, "`++`", "city.kava, line 350, column 38"), x - 1)) {
      if (closed.has(corner(x, y))) {
        firstClosed = corner(x, y);
        break search;
      }
    }
  }

  const far = corner($kava_i32(WIDTH - 1, "`-`", "city.kava, line 358, column 28"), $kava_i32(WIDTH - 1, "`-`", "city.kava, line 358, column 39"));
  const walk = []; if (!((Array.isArray(walk) && walk.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type walk: string[] failed (city.kava, line 359)");
  let at = walks.distance.has(far) ? far : "";
  while (at !== "") {
    walk.unshift(at);
    at = walks.previous.has(at) ? $kava_held(walks.previous.get(at), "`get`", "city.kava, line 363, column 50") : "";
  }

  let totalDistance = 0; if (!($kava_is_i64(totalDistance))) $kava_fail("kava: type totalDistance: i64 failed (city.kava, line 366)");
  for (const d of walks.distance.values()) totalDistance = $kava_i64(totalDistance + ( d), "`+=`", "city.kava, line 367, column 58");
  const straight = Math.sqrt($kava_i32($kava_pow_i32(($kava_i32(WIDTH - 1, "`-`", "city.kava, line 368, column 37")) , 2, "`**`", "city.kava, line 368, column 42") * 2, "`*`", "city.kava, line 368, column 47"));
  add(checksum, String(walks.distance.size), String(totalDistance), String(walk.length), firstClosed);
  sums.push(checksum.sum);
  if (talk) {
    console.log(`streets: ${WIDTH}x${WIDTH} corners, ${closed.size} closed (first ${firstClosed}), ${walks.distance.size} reachable`);
    console.log(`  the far corner is ${walks.distance.has(far) ? String($kava_held(walks.distance.get(far), "`get`", "city.kava, line 373, column 88")) : "unreachable"} blocks away, ${Math.round(straight * 100)} hundredths as the crow flies, ${walk.length} corners on the way`);
    console.log(`  checksum ${checksum.sum}`);
  }

  // ── Stage 5: which house numbers are prime, by the sieve of Eratosthenes ──

  const LIMIT = $kava_i32(size * 300, "`*`", "city.kava, line 379, column 22");
  const isPrime = []; if (!((Array.isArray(isPrime) && isPrime.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type isPrime: boolean[] failed (city.kava, line 380)");
  for (let n = 0; n <= LIMIT; (n = $kava_i32(n + 1, "`++`", "city.kava, line 381, column 37"), n - 1)) isPrime.push(n >= 2);
  for (let p = 2; $kava_i32(p * p, "`*`", "city.kava, line 382, column 26") <= LIMIT; (p = $kava_i32(p + 1, "`++`", "city.kava, line 382, column 41"), p - 1)) {
    if (!$kava_item(isPrime, (p), "`[]`", "city.kava, line 383, column 17")) continue;
    for (let multiple = $kava_i32(p * p, "`*`", "city.kava, line 384, column 32"); multiple <= LIMIT; multiple = $kava_i32(multiple + ( p), "`+=`", "city.kava, line 384, column 65")) $kava_slot(isPrime, (multiple), "`[]`", "city.kava, line 384, column 78").item = false;
  }
  let primeCount = 0; if (!($kava_is_i32(primeCount))) $kava_fail("kava: type primeCount: i32 failed (city.kava, line 386)");
  for (let n = 0; n <= LIMIT; (n = $kava_i32(n + 1, "`++`", "city.kava, line 387, column 37"), n - 1)) if ($kava_item(isPrime, (n), "`[]`", "city.kava, line 387, column 52")) (primeCount = $kava_i32(primeCount + 1, "`++`", "city.kava, line 387, column 67"), primeCount - 1);
  // The residents who live at a prime, counted.
  let lucky = 0; if (!($kava_is_i32(lucky))) $kava_fail("kava: type lucky: i32 failed (city.kava, line 389)");
  for (const resident of residents) if ($kava_item(isPrime, (resident.house), "`[]`", "city.kava, line 390, column 48")) (lucky = $kava_i32(lucky + 1, "`++`", "city.kava, line 390, column 71"), lucky - 1);
  const largest = isPrime.lastIndexOf(true);
  add(checksum, String(primeCount), String(lucky), String(largest));
  sums.push(checksum.sum);
  if (talk) console.log(`sieve: ${primeCount} primes up to ${LIMIT}, the largest ${largest}; ${lucky} residents live at a prime, checksum ${checksum.sum}`);

  // ── Stage 6: the newsletter, and its words counted ──

  let newsletter = ""; if (!(typeof newsletter === "string")) $kava_fail("kava: type newsletter: string failed (city.kava, line 398)");
  for (let issue = 1; issue <= $kava_i32(size * 4, "`*`", "city.kava, line 399, column 42"); (issue = $kava_i32(issue + 1, "`++`", "city.kava, line 399, column 52"), issue - 1)) {
    const pick = draw(random, residents.length);
    newsletter += `${$kava_item(NEWS, ($kava_rem_i64(issue , NEWS.length, "`%`", "city.kava, line 401, column 33")), "`[]`", "city.kava, line 401, column 26")} ${$kava_item(residents, (pick), "`[]`", "city.kava, line 401, column 60").name.toUpperCase()} of ${$kava_item(residents, (pick), "`[]`", "city.kava, line 401, column 101").district} writes in. `;
  }

  const counts = new Map(); if (!((counts instanceof Map && Array.from(counts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i32($kava_value_1))))) $kava_fail("kava: type counts: Map<string, i32> failed (city.kava, line 404)");
  for (const raw of newsletter.split(" ")) {
    let word = raw.toLowerCase();
    for (const mark of MARKS) word = word.replaceAll(mark, "");
    if (word === "") continue;
    counts.set(word, $kava_i32((counts.has(word) ? $kava_held(counts.get(word), "`get`", "city.kava, line 409, column 49") : 0) + 1, "`+`", "city.kava, line 409, column 64"));
  }
  // Each word and how often it was used, the most used first, then by the word.
  const ranked = []; if (!((Array.isArray(ranked) && ranked.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["word", "count"]) && typeof $kava_item_1.word === "string" && $kava_is_i32($kava_item_1.count)))))) $kava_fail("kava: type ranked: Usage[] failed (city.kava, line 412)");
  for (const [word, count] of counts) ranked.push({ word, count });
  ranked.sort((a, b) => (a.count !== b.count ? $kava_i32(b.count - a.count, "`-`", "city.kava, line 414, column 56") : a.word < b.word ? -1 : 1));
  let longest = "";
  for (const word of counts.keys()) if (word.length > longest.length) longest = word;
  for (let k = 0; k < Math.min(10, ranked.length); (k = $kava_i64(k + 1, "`++`", "city.kava, line 417, column 58"), k - 1)) add(checksum, $kava_item(ranked, (k), "`[]`", "city.kava, line 417, column 88").word, String($kava_item(ranked, (k), "`[]`", "city.kava, line 417, column 111").count));
  add(checksum, longest);
  sums.push(checksum.sum);
  if (talk) {
    console.log(`words: ${counts.size} distinct, the longest "${longest}", checksum ${checksum.sum}`);
    const most = []; if (!((Array.isArray(most) && most.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type most: string[] failed (city.kava, line 422)");
    for (let k = 0; k < Math.min(4, ranked.length); (k = $kava_i64(k + 1, "`++`", "city.kava, line 423, column 59"), k - 1)) most.push(laidOut([`'${$kava_item(ranked, (k), "`[]`", "city.kava, line 423, column 92").word}'`, `${$kava_item(ranked, (k), "`[]`", "city.kava, line 423, column 114").count}`], "[", "]", 2));
    console.log(`most used: ${laidOut(most, "[", "]", 0)}`);
    console.log(`${"headline:".padEnd(12, " ")}${newsletter.slice(0, $kava_i64(newsletter.indexOf(".") + 1, "`+`", "city.kava, line 425, column 94"))}`);
  }

  // ── The evening's count: the lights on at each hour, 19:00 to 22:00 ──

  for (let hour = 19; hour <= 22; (hour = $kava_i32(hour + 1, "`++`", "city.kava, line 430, column 44"), hour - 1)) add(checksum, String(hour), String(litIn(residents, hour)));
  sums.push(checksum.sum);

  { const result = { sums, residents }; if (!(($kava_is_record(result, ["sums", "residents"]) && (Array.isArray(result.sums) && result.sums.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(result.residents) && result.residents.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string")))))) $kava_fail("kava: type result: Day failed (city.kava, line 212)"); return result; }
}

// ── The days, each stage's checksum kept in a ledger of its own ──

const ledgers = []; if (!((Array.isArray(ledgers) && ledgers.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["sum"]) && $kava_is_i32($kava_item_1.sum)))))) $kava_fail("kava: type ledgers: Checksum[] failed (city.kava, line 438)");
for (const stage of STAGES) ledgers.push({ sum: 7 });
let lastCity = []; if (!((Array.isArray(lastCity) && lastCity.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string"))))) $kava_fail("kava: type lastCity: Resident[] failed (city.kava, line 440)");
for (let round = 0; round < rounds; (round = $kava_i32(round + 1, "`++`", "city.kava, line 441, column 47"), round - 1)) {
  const today = day($kava_i32(2026 + round, "`+`", "city.kava, line 442, column 31"), round === 0); if (!(($kava_is_record(today, ["sums", "residents"]) && (Array.isArray(today.sums) && today.sums.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(today.residents) && today.residents.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string")))))) $kava_fail("kava: type today: Day failed (city.kava, line 442)");
  for (let k = 0; k < today.sums.length; (k = $kava_i64(k + 1, "`++`", "city.kava, line 443, column 48"), k - 1)) {
    const ledger = { sum: $kava_item(ledgers, (k), "`[]`", "city.kava, line 444, column 44").sum }; if (!(($kava_is_record(ledger, ["sum"]) && $kava_is_i32(ledger.sum)))) $kava_fail("kava: type ledger: Checksum failed (city.kava, line 444)");
    add(ledger, String($kava_item(today.sums, (k), "`[]`", "city.kava, line 445, column 40")));
    $kava_slot(ledgers, (k), "`[]`", "city.kava, line 446, column 12").item = ledger;
  }
  lastCity = today.residents;
}

// ── The finale: evening falls on the last day's city, in order ──
// (Timers run only in the playground, not in typed Kava, so the evening is
// a loop: the lines come in the order node's timers printed them.)

console.log(`${rounds} days in the city; the last waits for evening`);
for (let hour = 19; hour <= 22; (hour = $kava_i32(hour + 1, "`++`", "city.kava, line 456, column 42"), hour - 1)) console.log(`${hour}:00, lights on in ${litIn(lastCity, hour)} homes`);
const combined = { sum: 7 }; if (!(($kava_is_record(combined, ["sum"]) && $kava_is_i32(combined.sum)))) $kava_fail("kava: type combined: Checksum failed (city.kava, line 457)");
for (const ledger of ledgers) add(combined, String(ledger.sum));
const stageSums = []; if (!((Array.isArray(stageSums) && stageSums.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type stageSums: string[] failed (city.kava, line 459)");
for (let k = 0; k < STAGES.length; (k = $kava_i64(k + 1, "`++`", "city.kava, line 460, column 42"), k - 1)) stageSums.push(`${$kava_item(STAGES, (k), "`[]`", "city.kava, line 460, column 70")} ${$kava_item(ledgers, (k), "`[]`", "city.kava, line 460, column 84").sum}`);
console.log(`ledgers: ${stageSums.join(", ")}`);
const report = [`rounds: ${rounds}`, `size: ${size}`, "done: true", `combined: ${combined.sum}`]; if (!((Array.isArray(report) && report.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type report: string[] failed (city.kava, line 462)");
console.log(`midnight: ${laidOut(report, "{", "}", 0)}`);
function $kava_fail(message) {
  throw new Error(message);
}
function $kava_is_i32(v) {
  return Number.isInteger(v) && v >= -2147483648 && v <= 2147483647
    && !Object.is(v, -0);
}
function $kava_is_i64(v) {
  return Number.isSafeInteger(v) && !Object.is(v, -0);
}
function $kava_is_record(v, keys) {
  return typeof v === "object" && v !== null && !Array.isArray(v)
    && Object.keys(v).length === keys.length
    && keys.every((k) => Object.prototype.hasOwnProperty.call(v, k));
}
function $kava_poison(message) {
  const fail = () => $kava_fail(message);
  return new Proxy({}, {
    get: fail, set: fail, has: fail, deleteProperty: fail, ownKeys: fail,
    getOwnPropertyDescriptor: fail, defineProperty: fail, getPrototypeOf: fail,
  });
}
function $kava_live(v) {
  if (v !== null && v !== undefined) { v["$kava live"]; }
  return v;
}
function $kava_lend(v, message) {
  if (v === null || (typeof v !== "object" && typeof v !== "function")) {
    return v;
  }
  const fail = () => $kava_fail(message);
  const collection = v instanceof Map || v instanceof Set;
  const writes = ["set", "add", "delete", "clear", $kava_take()];
  // A counted build calls a method by its site's key, a Symbol.
  const names = globalThis.$kava_key_names;
  const name_of = (key) => (names && names.has(key) ? names.get(key) : key);
  return new Proxy(v, {
    get(target, key) {
      const x = Reflect.get(target, key, target);
      if (collection && typeof x === "function") {
        if (writes.includes(name_of(key))) { return fail; }
        return (...args) => $kava_lend(x.apply(target, args), message);
      }
      return typeof x === "function" ? x : $kava_lend(x, message);
    },
    set: fail, defineProperty: fail, deleteProperty: fail, setPrototypeOf: fail,
  });
}
function $kava_take() {
  if ($kava_take.key === undefined) {
    const key = Symbol("kava take");
    const put = (proto, value) => Object.defineProperty(proto, key, { value });
    put(Map.prototype, function (k) {
      const v = this.get(k);
      this.delete(k);
      return v;
    });
    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });
    put(Object.prototype, function () {
      throw new Error("kava: `take` moves an item out of a Map or an Array");
    });
    $kava_take.key = key;
  }
  return $kava_take.key;
}
function $kava_trap(said, place) {
  process.stderr.write("kava: " + said + " (" + place + ")\n");
  process.exit(1);
}
function $kava_i32(v, what, place) {
  if (v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("i32 overflow: " + what, place);
}
function $kava_i64(v, what, place) {
  if (v >= -9007199254740991 && v <= 9007199254740991) return v + 0;
  $kava_trap("i64 overflow: " + what, place);
}
function $kava_rem_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_rem_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.trunc(a / b), what, place);
}
function $kava_floor_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.floor(a / b), what, place);
}
function $kava_floor_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.floor(a / b), what, place);
}
function $kava_pow(base, exponent, fits, named, what, place) {
  if (exponent < 0) {
    if (base === 1) return 1;
    if (base === -1) return exponent % 2 === 0 ? 1 : -1;
    $kava_trap(named + " power with a negative exponent: " + what, place);
  }
  let result = 1;
  while (exponent > 0) {
    if (exponent % 2 !== 0) result = fits(result * base, what, place);
    exponent = Math.trunc(exponent / 2);
    if (exponent > 0) base = fits(base * base, what, place);
  }
  return result + 0;
}
function $kava_pow_i32(a, b, what, place) {
  return $kava_pow(a, b, $kava_i32, "i32", what, place);
}
function $kava_pow_i64(a, b, what, place) {
  return $kava_pow(a, b, $kava_i64, "i64", what, place);
}
function $kava_wrap_i32(v) {
  return v | 0;
}
function $kava_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.trunc(a / b), what, place);
}
function $kava_to_i32(v, place) {
  if (Number.isInteger(v) && v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("toI32 of " + v + " traps: no i32 holds it", place);
}
function $kava_item(xs, i, what, place) {
  const inside = Number.isInteger(i) && i >= 0 && i < xs.length;
  if (inside) return xs[i];
  $kava_trap("item read outside the array: " + what, place);
}
function $kava_slot(xs, i, what, place) {
  return { set item(v) {
    if (Number.isInteger(i) && i >= 0 && i <= xs.length) { xs[i] = v; return; }
    $kava_trap("item stored outside the array: " + what, place);
  } };
}
function $kava_held(v, what, place) {
  if (v !== undefined) return v;
  $kava_trap(what.slice(1, -1) + " of a key the Map doesn't hold: " + what, place);
}
function $kava_to_i64(v, place) {
  if (Number.isSafeInteger(v)) return v + 0;
  $kava_trap("toI64 of " + v + " traps: no i64 holds it", place);
}
function $kava_edge_byDistrictThenAge(f) {
  return (...$kava_a) => { if (!(($kava_is_record($kava_a[0], ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_a[0].id) && typeof $kava_a[0].name === "string" && typeof $kava_a[0].district === "string" && $kava_is_i32($kava_a[0].age) && $kava_is_i32($kava_a[0].house) && typeof $kava_a[0].job === "string"))) $kava_fail("kava: type a: Resident failed (city.kava, line 64)"); if (!(($kava_is_record($kava_a[1], ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_a[1].id) && typeof $kava_a[1].name === "string" && typeof $kava_a[1].district === "string" && $kava_is_i32($kava_a[1].age) && $kava_is_i32($kava_a[1].house) && typeof $kava_a[1].job === "string"))) $kava_fail("kava: type b: Resident failed (city.kava, line 64)"); return f(...$kava_a); };
}
