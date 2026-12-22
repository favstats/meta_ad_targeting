import test from 'node:test'; import assert from 'node:assert/strict'; import { createRequire } from 'node:module';
const { people, uniq, Stories } = createRequire(import.meta.url)('../dashboard/scenes.js');
// Page 1 advertises in three countries (dots 0, 2, 3), the others in one.
const Pt = { id: [10, 11, 12, 13, 14], c: [0, 0, 1, 2, 1], u: [90, 50, 30, 0, 0], kind: [0, 0, 0, 1, 1], bare: [0, 2, 2, 2, 2], p: [1, 0, 1, 1, 0] };
const x = { Pt, N: 5, who: [0, 1, 2, 3, 4] };

test('a page in several countries is one advertiser, with its money added up', () => {
  const e = people(x);
  assert.deepEqual(e.map(q => [q.i, q.u, q.all]), [[0, 120, [0, 2, 3]], [1, 50, [1]], [4, 0, [4]]]);
  assert.deepEqual(e.map(q => q.small), [false, false, true]);
  assert.equal(uniq(x, [0, 2, 3, 4]), 2);
});
test('without links every dot counts for itself', () => assert.equal(people({ ...x, Pt: { ...Pt, p: undefined } }).length, 5));
test('one country only knows its own dots', () => assert.deepEqual(people({ ...x, who: [2, 4] }).map(q => q.u), [30, 0]));
test('someone who named the payer in one country did not hide it everywhere', () => {
  const s = Stories.advertisers.find(q => q.id == 'disclaimer').counts({ ...x, ents: people(x) });
  assert.deepEqual(s, { never: 2, some: 1, always: 0 });
});
const aim = (u, s) => ({ Pt: { id: u, c: u.map(() => 0), u, kind: u.map(() => 0), s, g: u.map(() => 0) }, N: u.length, who: u.map((_, i) => i), world: true, inn: '', sel: -1, per: { snaps: ['2026-12-20'] }, aimed: true, nm: i => 'P' + i, D: { countries: [] } });
const gender = Stories.targeting.find(q => q.id == 'gender'), many = (n, v) => Array(n).fill(v);
test('a ratio is about the advertisers, and twice is called twice', () => {
  const x = aim([...many(20, 10), ...many(5, 2000), ...many(5, 1000)], [...many(20, 0), ...many(5, 1), ...many(5, 2)]);
  assert.equal(gender.text(x).h, 'Advertisers who focus on women spend twice as much as those who focus on men');
});
test('no ratio is built on a few dollars or a handful of advertisers', () => {
  assert.ok(gender.text(aim([...many(20, 10), ...many(5, 2000), ...many(5, 3)], [...many(20, 0), ...many(5, 1), ...many(5, 2)])).thin);
  assert.ok(gender.text(aim([...many(20, 10), ...many(5, 2000), 9000], [...many(20, 0), ...many(5, 1), 2])).thin);
});
const growth = Stories.pipeline.find(q => q.id == 'growth');
test('a stray early file does not stretch the picture over an empty year', () => {
  const x = { sel: -1, D: { countries: [] }, health: { archive: { reports: 1 }, files: { US: { last_7_days: { r: [['2023-01-01', '2023-01-01'], ['2023-12-01', '2024-06-30']] } } } } };
  assert.match(growth.text(x).s, /since December 2023/);
});
test('amounts that cannot be converted are not called small', () => {
  const bare = Stories.advertisers.find(q => q.id == 'disclaimer'), n = 30, all = v => Array(n).fill(v);
  const say = kind => { const x = { Pt: { u: all(0), kind: all(kind), bare: all(2), c: all(0) }, N: n, who: all(0).map((_, i) => i), sel: 0, world: false, inn: ' in Venezuela', D: { countries: [{ name: 'Venezuela', cc: 'VE' }] } }; return bare.text({ ...x, ents: people(x) }).s };
  assert.match(say(1), /spent very little/); assert.doesNotMatch(say(2), /spent very little/);
});

// Lifelong reports: ids 0-3 are in view, page "Old Giant" is not.
const LIFE = { end: '2026-12-18', world: { u: 1000000, n: 5000, one: 700000, bins: { n: [2000, 1500, 1000, 400, 90, 10], u: [0, 50000, 100000, 150000, 200000, 500000] },
  top: { name: ['Old Giant', 'P0', 'P1'], u: [300000, 90000, 5000], ids: [[], [0], [1]] } }, countries: { US: { u: 800000, n: 4000, one: 1, bins: { n: [4000, 0, 0, 0, 0, 0], u: [0, 0, 0, 0, 0, 0] }, top: { name: [], u: [], id: [] } } } };
// Pt.l is the place level from the targeting files, a trap for anything else called l.
const lived = (u, life, more = {}) => ({ Pt: { id: u.map((_, i) => i), c: u.map(() => 0), u, life, l: u.map(() => 1), kind: u.map(() => 0) }, N: u.length, who: u.map((_, i) => i), at: new Map(u.map((_, i) => [i, i])), sel: -1, world: true, inn: '', life: LIFE, nm: i => 'P' + i,
  per: { n: 30, from: '2026-11-20', to: '2026-12-19', label: 'in the 30 days to 19 December 2026' }, D: { countries: [{ cc: 'US', name: 'United States', u: u.reduce((a, b) => a + b, 0) }], world: { u: u.reduce((a, b) => a + b, 0), n: u.length } }, ...more });
const at = (story, id) => Stories[story].find(q => q.id == id);
test('a small share of the total is not rounded away', () => assert.match(at('spend', 'share').text(lived([5000, 3400], [90000, 5000])).h, /0\.8%/));
test('a newcomer spent nearly everything in this period', () => {
  const n = 40, x = lived([...many(n, 95), ...many(n, 10)], [...many(n, 100), ...many(n, 1000)]), t = at('advertisers', 'newcomers').text(x);
  assert.match(t.h, /^50% /); assert.match(t.s, /40 advertisers/);
  assert.equal(at('advertisers', 'newcomers').ok({ ...x, per: { ...x.per, to: '2025-12-19' } }), false, 'old periods say nothing about who is new today');
});
test('money of advertisers who are not in this period counts as gone', () => assert.match(at('alltime', 'gone').text(lived([5, 5], [200000, 50000])).h, /^75% /));
test('the hall of fame knows who is still there', () => {
  const l = at('alltime', 'legends').rows(lived([5, 5], [90000, 5000]));
  assert.deepEqual(l.map(q => [q.name, q.on]), [['Old Giant', false], ['P0', true], ['P1', true]]);
});
test('few advertisers paid much of it', () => assert.match(at('alltime', 'ladder').text(lived([5], [5])).h, /^Ten .*50%/));
const ADS = { US: { n: 80, button: [20, 30, 5, 5, 0, 5, 5, 5, 0, 5], format: [50, 20, 5, 5, 0, 0], app: [40, 30, 10], years: { 2020: 60, 2022: 20 } }, BR: { n: 20, button: [5, 0, 5, 0, 10, 0, 0, 0, 0, 0], format: [5, 15, 0, 0, 0, 0], app: [10, 5, 5], years: { 2022: 20 } } };
test('sample ads are counted together, and only shown where there are some', () => {
  const x = lived([5], [5], { ads: ADS });
  assert.match(at('alltime', 'format').text(x).h, /55%/); assert.match(at('alltime', 'format').text(x).n, /2020 (to|and) 2022/);
  assert.equal(at('alltime', 'button').ok({ ...x, sel: 0, D: { countries: [{ cc: 'FR', name: 'France' }] } }), false);
});
test('without the new files the old stories stay as they were', () => {
  const x = lived([5], [5], { life: undefined });
  for (const [s, id] of [['spend', 'share'], ['advertisers', 'newcomers'], ['alltime', 'gone'], ['alltime', 'button']]) assert.ok(!at(s, id).ok(x), id);
});
test('every link of the author is a full address', () => {
  const A = createRequire(import.meta.url)('../dashboard/author.js');
  for (const k of ['links', 'papers', 'packages', 'trackers', 'data']) for (const l of A[k]) { const u = l[l.length - 1]; assert.match(u, /^https:\/\/[^ ]+$/, u) }
});
test('old dates never claim to be about now', () => {
  const x = lived([5, 5], [90000, 5000]), old = { ...x, per: { ...x.per, from: '2024-10-01', to: '2024-10-30', label: 'in October 2024' } };
  assert.ok(at('alltime', 'gone').ok(x)); assert.ok(!at('alltime', 'gone').ok(old));
  assert.match(at('alltime', 'legends').text(x).s, /still ran ads/); assert.doesNotMatch(at('alltime', 'legends').text(old).s, /still/);
});
test('drawings do not fade when a country is chosen', () => {
  const n = 9000, x = { sel: 3, small: false, box: { x0: 400, x1: 1200, y0: 28, y1: 700 }, shuffle: many(n, 0).map((_, i) => i), seed: many(n, .5), glyphs: () => ({ d: 3, at: many(500, [0, 0]) }), repos: { years: { 2022: 19, 2023: 238 } }, tw: t => t.length * 7, health: { archive: { shelves: { 'reports lifelong': 5000 } } } };
  for (const [story, id] of [['author', 'name'], ['author', 'papers'], ['author', 'packages'], ['author', 'trackers'], ['author', 'repos'], ['pipeline', 'shelves']]) {
    const out = new Float32Array(n * 4), hue = new Float32Array(n * 2).fill(0); at(story, id).lay(x, out, hue); let seen = 0;
    for (let i = 0; i < n; i++) if (out[i * 4 + 3] > 0) { seen++; assert.equal(hue[i * 2 + 1], 3, `${id} dot ${i}`) }
    assert.ok(seen > 100, id);
  }
});
