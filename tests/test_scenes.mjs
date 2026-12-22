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
