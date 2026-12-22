// The four stories. A scene has text and a place for every dot. Both come from the data at hand, so they
// follow the chosen dates, and the chosen country where that makes sense.
//
//   ok(x)          can this scene be told with the data there is?
//   text(x)        { h: headline, s: text, n: small print }
//   lay(x, out, hue)  writes x, y, size, alpha per dot, and colour and country; returns the labels
//
// x is the state app.js hands over: the points Pt, the indices in view `who`, the drawing box and so on.
(root => {
  const node = typeof module == 'object' && module.exports;
  const S = node ? require('./shapes.js') : root.Shapes, F = node ? require('./format.js') : root.Fmt, Period = node ? require('./period.js') : root.Period;
  const { usd, num, pc, pcw, cap, nth, list, n: count, times } = F;
  const INK = 0, BLUE = 1, ORANGE = 2, GREEN = 3, MUTE = 4, MARK = 5;
  const EU_STOP = '2025-10-06', EU = new Set('AT BE BG HR CY CZ DK EE FI FR DE GR HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE GF GP MQ RE YT MF'.split(' '));
  const METHOD = ['Lookalike audiences', 'Custom audiences', 'Interests', 'Age, gender and place only', 'No targeting record'];
  const KIND = ['Politicians', 'Parties and political groups', 'Charities and causes', 'Government', 'News and media', 'Creators and public figures', 'Companies and other pages'], PLURAL = k => k == 3 ? 'Governments' : KIND[k];

  /* ---------- Arithmetic ---------- */
  const money = (x, ids) => ids.reduce((s, i) => s + x.Pt.u[i], 0);
  const by = (x, key, n, ids = x.who) => { const g = Array.from({ length: n }, () => []); for (const i of ids) { const k = key(i); if (k >= 0 && k < n) g[k].push(i) } return g };
  const share = (a, b) => b ? a / b : 0;
  // A page has one dot in every country where it advertises. When counting advertisers it counts once.
  const key = (x, i) => x.Pt.p?.[i] || -1 - i;
  const uniq = (x, ids) => new Set(ids.map(i => key(x, i))).size;
  function people(x) { const m = new Map(); for (const i of x.who) { const k = key(x, i), e = m.get(k); if (e) { e.u += x.Pt.u[i]; e.all.push(i); e.small &&= x.Pt.kind[i] == 1 } else m.set(k, { i, u: x.Pt.u[i], all: [i], small: x.Pt.kind[i] == 1 }) }
    return [...m.values()].sort((a, b) => b.u - a.u) }
  // Only advertisers of some size are called by name. Many small ones are private people.
  const NAMED = 1000, named = (x, ids) => ids.find(i => x.Pt.u[i] >= NAMED);
  const few = (x, n, what) => ({ h: `Too little data for this step${x.inn}`, s: `Only ${count(n, 'advertiser')}${x.inn} ${n == 1 ? 'has' : 'have'} ${what} in this period. Clear the country or pick longer dates to see it.`, n: '', thin: true });
  const ds = x => i => .95 + 58 * x.weight(x.Pt.u[i]);

  /* ---------- Shared pictures ---------- */
  const paint = (hue, ids, c) => { for (const i of ids) hue[i * 2] = c };
  // Clusters with a name and an amount above each. groups: {ids, name, sub?, hue?, size?}
  function clusters(x, out, hue, groups, opt = {}) {
    const size = opt.size || ds(x), sub = g => g.sub ?? usd(money(x, g.ids));
    const lab = groups.map(g => ({ t: g.name, s: sub(g) })), l = S.bubbles(groups.map((g, k) => ({ ids: g.ids, w: Math.max(x.tw(lab[k].t, true), x.tw(lab[k].s)) + 6 })), size, x.box, out, { gap: x.small ? 5 : 10, label: x.small ? 32 : 36, max: opt.max });
    groups.forEach((g, k) => g.hue !== undefined && paint(hue, g.ids, g.hue));
    return l.map((p, k) => ({ x: p.x, y: p.y - p.r - (x.small ? 33 : 37), t: lab[k].t, s: lab[k].s, a: 'c' }));
  }
  const globe = (x, out, { only, hue, h } = {}) => {
    for (let i = 0; i < x.N; i++) { const on = !only || only(i); S.put(out, i, 0, 0, (on || !only ? x.size[i] : 1.1) * (x.small ? .62 : 1), on ? .8 : .1); if (on && h !== undefined) hue[i * 2] = h }
    return [];
  };

  /* ---------- Spend ---------- */
  const big = x => x.D.countries.map((c, i) => i).filter(i => x.D.countries[i].u > 0).sort((a, b) => x.D.countries[b].u - x.D.countries[a].u);
  const nameIn = c => (/^(US|GB|NL|PH|AE|BS|GM|CF|CD|DO|MV|SB|KM|MH|VI|VG|KY|TC|FK|FO|CK)$/.test(c.cc) ? 'the ' : '') + c.name;
  const euNote = x => x.per.from >= EU_STOP ? 'EU countries are empty because Meta stopped political ads there in October 2025.' : x.per.to >= EU_STOP ? 'EU countries only count up to October 2025, when Meta stopped political ads there.' : '';

  const map = { id: 'map', globe: true, world: true,
    text(x) {
      const o = big(x), w = x.D.world;
      if (x.sel >= 0) { const c = x.D.countries[x.sel], r = o.indexOf(x.sel);
        return r < 0 ? { h: c.n ? `No exact amounts for ${nameIn(c)}` : `No reports for ${nameIn(c)}`, s: c.n ? `${num(c.n)} advertisers ran ads here ${x.per.label}, but Meta gives no amount that can be turned into dollars.` : `Meta published nothing for this place ${x.per.label}.`, n: euNote(x) }
          : { h: `${usd(c.u)} went to ads in ${nameIn(c)}`, s: `Political and issue ads on Meta, ${x.per.label}. That is ${r ? `the ${nth(r + 1)} largest amount` : 'the largest amount'} of ${w.active} countries, paid by ${num(c.n)} advertisers. Most steps below are now about ${nameIn(c)}.`, n: 'Dots sit in the right country but at random spots inside it.' } }
      const t = x.D.countries[o[0]], n = Math.round(t.u / w.u * 100);
      return { h: `${n} of every 100 dollars went to ads in ${nameIn(t)}`, s: `Political and issue ads on Meta, ${x.per.label}, in ${w.active} countries. Each dot is an advertiser. Bigger dots spent more. Scroll, and the dots will rearrange themselves.`, n: `Dots sit in the right country but at random spots inside it. ${euNote(x)}` };
    },
    lay: (x, out) => globe(x, out) };

  const countries = { id: 'countries', world: true,
    parts(x) { const o = big(x), top = o.slice(0, x.small ? 7 : 14); return { o, top, rest: new Set(o.slice(top.length)) } },
    text(x) { const { o } = this.parts(x), w = x.D.world, ten = o.slice(0, 10).reduce((s, i) => s + x.D.countries[i].u, 0), C = x.D.countries;
      return { h: `Ten countries take ${pcw(ten / w.u)} of the money`, s: `The dots leave the map and gather by country. A dot’s size shows its spending, and the pale rims are the many who spent next to nothing. ${cap(nameIn(C[o[0]]))} alone comes to ${usd(C[o[0]].u)}, ${nameIn(C[o[1]])} to ${usd(C[o[1]].u)}. All ${o.length - 10} countries outside the top ten share ${usd(w.u - ten)}.`, n: '' } },
    ok: x => big(x).length > 14,
    lay(x, out, hue) { const { top, rest } = this.parts(x), slot = new Map(top.map((c, k) => [c, k])), all = [...Array(x.N).keys()];
      const g = by(x, i => slot.get(x.Pt.c[i]) ?? (rest.has(x.Pt.c[i]) ? top.length : -1), top.length + 1, all);
      return clusters(x, out, hue, g.map((ids, k) => ({ ids, name: k < top.length ? x.D.countries[top[k]].name : `${rest.size} others` }))) } };

  const person = { id: 'person', world: true,
    rows: x => x.D.countries.map((c, i) => ({ i, c, p: x.people[c.cc], v: x.people[c.cc] ? c.u / x.people[c.cc] * 1000 : 0 })).filter(r => r.p >= 1e6 && r.v > 0).sort((a, b) => b.v - a.v),
    ok: x => x.people && person.rows(x).length > 20,
    text(x) { const r = person.rows(x), us = r.findIndex(q => q.i == big(x)[0]), tie = Math.round(r[0].v) == Math.round(r[1].v), $ = q => `$${q.v < 10 || tie ? q.v.toFixed(2) : Math.round(q.v)}`, me = x.sel >= 0 ? r.findIndex(q => q.i == x.sel) : -1;
      return { h: us ? `Per person, ${nameIn(r[0].c)} comes first` : `${cap(nameIn(r[0].c))} leads per person, too`, s: `Now every cluster is divided by the number of people who live there. ${cap(nameIn(r[0].c))} saw ${$(r[0])} of ads per 1,000 residents, ${nameIn(r[1].c)} ${$(r[1])} and ${nameIn(r[2].c)} ${$(r[2])}.${us > 2 ? ` ${cap(nameIn(r[us].c))} falls to ${nth(us + 1)} place with ${$(r[us])}.` : ''}${me > 2 && me != us ? ` ${cap(nameIn(r[me].c))} is ${nth(me + 1)} with ${$(r[me])}.` : ''}`, n: 'Countries with fewer than a million people are left out. Population: World Bank, 2024.' } },
    lay(x, out, hue) { const r = person.rows(x).slice(0, x.small ? 10 : 18), slot = new Map(r.map((q, k) => [q.i, k])), g = by(x, i => slot.get(x.Pt.c[i]) ?? -1, r.length, [...Array(x.N).keys()]);
      const s0 = ds(x), base = r[0].v, f = r.map((q, k) => Math.sqrt(q.v / base * 2.2e5 / Math.max(1, g[k].reduce((s, i) => s + s0(i) ** 2, 0))));   // each cluster's area becomes its amount per person
      return clusters(x, out, hue, r.map((q, k) => ({ ids: g[k], name: q.c.name, sub: `$${q.v < 10 ? q.v.toFixed(2) : Math.round(q.v)} per 1,000` })), { size: i => s0(i) * f[slot.get(x.Pt.c[i])], max: 6 }) } };

  const onePercent = { id: 'percent',
    cut: x => { const l = x.ents.filter(e => e.u > 0 || e.small), k = Math.max(1, Math.round(l.length / 100)); return [l.slice(0, k), l.slice(k)] },
    text(x) { const [a, b] = this.cut(x), sum = l => l.reduce((s, e) => s + e.u, 0), t = sum(a) + sum(b); if (a.length + b.length < 100 || !t) return few(x, a.length + b.length, 'reports');
      const mid = b[Math.floor((a.length + b.length) / 2) - a.length], small = b.filter(e => e.small).length;
      return { h: `The top 1% of advertisers${x.inn} paid ${pcw(sum(a) / t)} of the total`, s: `That is ${count(a.length, 'advertiser')} with ${usd(sum(a))}. The other ${num(b.length)} share ${usd(sum(b))}. ${mid.small ? 'More than half of all advertisers spent so little that Meta only says “100 or less”.' : `The advertiser in the middle of the ranking spent ${usd(mid.u)}${small ? `, and ${num(small)} spent so little that Meta only says “100 or less”` : ''}.`}`, n: '' } },
    lay(x, out, hue) { const [a, b] = this.cut(x).map(l => l.flatMap(e => e.all).sort((i, j) => x.Pt.u[j] - x.Pt.u[i])); return clusters(x, out, hue, [{ ids: a, name: 'Top 1%', hue: MARK }, { ids: b, name: 'Other 99%' }]) } };

  const ten = { id: 'ten',
    pick: x => x.ents.filter(e => e.u > 0).slice(0, 10),
    text(x) { const t = this.pick(x), all = money(x, x.who), u = t.reduce((s, e) => s + e.u, 0); if (t.length < 10) return few(x, t.length, 'an exact amount');
      return { h: `Ten advertisers${x.inn} spent ${usd(u)}`, s: `That is ${pcw(u / all)} of the total. ${x.nm(t[0].i)} leads with ${usd(t[0].u)}, followed by ${x.nm(t[1].i)} with ${usd(t[1].u)} and ${x.nm(t[2].i)} with ${usd(t[2].u)}. Everyone else settles as dust on the floor.`, n: x.world ? 'Spending in several countries is added up.' : '' } },
    lay(x, out, hue) { const t = this.pick(x), at = new Map(t.map(e => [e.i, e.u])), b = x.box, s = ds(x), base = Math.sqrt((b.x1 - b.x0) * (b.y1 - b.y0) * .2 / Math.max(1, t.reduce((q, e) => q + e.u, 0)));
      for (const i of x.who) if (!at.has(i)) { const r = x.seed[i], q = (r * 7919) % 1; S.put(out, i, b.x0 + r * (b.x1 - b.x0), b.y1 - 2 - q * q * 26, Math.min(4, s(i)), .4) }
      const l = S.bubbles(t.map(e => ({ ids: [e.i], w: Math.min(150, Math.max(x.tw(x.nm(e.i), true), x.tw(usd(e.u)))) + 6 })), i => base * Math.sqrt(at.get(i)), { ...b, y1: b.y1 - 36 }, out, { gap: 8, label: 36, max: 1.4 });
      paint(hue, t.map(e => e.i), MARK);
      return l.map((p, k) => ({ x: p.x, y: p.y - p.r - 37, t: x.nm(t[k].i), s: usd(t[k].u), a: 'c', w: 150 })) } };

  // Months. One dot is an amount of money here, not an advertiser.
  const sumM = (m, f) => { let s = 0; for (const cc in m.usd) if (f(cc)) s += m.usd[cc]; return s };
  const monthRows = x => x.months ? Object.entries(x.months).map(([end, m]) => ({ end, m, v: x.sel >= 0 ? m.usd[x.D.countries[x.sel].cc] || 0 : sumM(m, () => true) })) : [];
  function monthPicture(x, out, hue, part, legend, focus) {
    const r = monthRows(x), b = { ...x.box, y0: x.box.y0 + 40, y1: x.box.y1 - 24 }, cols = r.map(q => ({ parts: x.sel >= 0 ? [{ v: q.v, hue: part(x.D.countries[x.sel].cc, q), c: x.sel }] : [0, 1, 2].map(k => ({ k, v: 0 })) }));
    if (x.sel < 0) r.forEach((q, k) => { const h = new Map(); for (const cc in q.m.usd) { const c = part(cc, q); h.set(c, (h.get(c) || 0) + q.m.usd[cc]) } cols[k].parts = legend.map(([c]) => ({ v: h.get(c) || 0, hue: c })) });
    const s = S.stack(cols, x.shuffle, b, out, hue), L = [], peak = r.reduce((a, q, k) => q.v > r[a].v ? k : a, 0);
    r.forEach((q, k) => { if (q.end.slice(5, 7) == '01' || !k && q.end.slice(5, 7) < '09') L.push({ x: s.cols[k].x, y: b.y1 + 5, s: q.end.slice(0, 4), a: 'c' }) });
    const f = focus ? r.findIndex(q => q.end >= focus.end) : peak;
    L.push({ x: Math.min(Math.max(s.cols[f].x, x.box.x0 + 60), x.box.x1 - 60), y: s.cols[f].top - 40, t: focus?.t ?? F.my(r[f].end), s: focus?.s ?? usd(r[f].v), a: 'c' });
    if (x.sel < 0) legend.forEach(([c, t], k) => L.push({ x: x.box.x0, y: x.box.y0 + k * 19, t, a: 'l', c }));
    return { L, s, r };
  }
  const unitNote = x => { const u = x.scene?.unit; return `${u ? `Each dot is now ${usd(u)} of spending, not an advertiser. ` : ''}Amounts cover the 30 days up to each month’s end and stay the same whichever dates you pick.` };
  const months = { id: 'months', drift: .4,
    ok: x => monthRows(x).length > 5,
    text(x) { const r = monthRows(x), p = r.reduce((a, q) => q.v > a.v ? q : a), low = r.filter(q => q.v > 0).reduce((a, q) => q.v < a.v ? q : a, p), t = p.m.top;
      if (!p.v) return few(x, 0, 'a spending history');
      return { h: `The record${x.inn} is ${F.my(p.end)}: ${usd(p.v)}`, s: `The dots let go of their advertisers and become money: one column for every month since ${F.my(r[0].end)}. Spending rises before elections and falls right after.${x.world && t?.name?.length ? ` In the record month the biggest buyer was ${t.name[0]}, with ${usd(t.usd[0])} in 30 days.` : low.v < p.v ? ` The quietest month, ${F.my(low.end)}, saw ${usd(low.v)}.` : ''}`, n: unitNote(x) } },
    lay(x, out, hue) { const p = monthPicture(x, out, hue, cc => cc == 'US' ? INK : EU.has(cc) ? BLUE : ORANGE, [[INK, 'United States'], [BLUE, 'EU countries'], [ORANGE, 'Everywhere else']]); this.unit = p.s.unit; return p.L } };

  const leads = x => { const r = monthRows(x), out = []; for (const q of r) { const t = Object.entries(q.m.usd).sort((a, b) => b[1] - a[1]); out.push({ end: q.end, cc: t[0][0], v: t[0][1], next: t[1] }) }
    const n = {}; for (const q of out) n[q.cc] = (n[q.cc] || 0) + 1; const usual = Object.keys(n).sort((a, b) => n[b] - n[a])[0]; return { usual, all: out, odd: out.filter(q => q.cc != usual).sort((a, b) => b.v - a.v) } };
  const overtake = { id: 'overtake', world: true, drift: .4,
    ok: x => x.sel < 0 && monthRows(x).length > 5 && leads(x).odd.length > 0,
    text(x) { const l = leads(x), q = l.odd[0], C = cc => nameIn(x.D.countries.find(c => c.cc == cc)), before = monthRows(x).map(m => ({ end: m.end, v: m.m.usd[q.cc] || 0 })).filter(m => m.end != q.end && Math.abs(Date.parse(m.end) - Date.parse(q.end)) > 1e10).sort((a, b) => b.v - a.v)[0];
      return { h: `In ${F.my(q.end)}, ${C(q.cc)} outspent ${C(q.next[0])}`, s: `${cap(C(l.usual))} leads in ${count(l.all.filter(m => m.cc == l.usual).length, 'month')} of ${l.all.length}. ${l.odd.length == 1 ? 'This is the only exception' : 'This is the clearest exception'}: ${usd(q.v)} against ${usd(q.next[1])}. ${cap(C(q.cc))}’s earlier peak was ${F.my(before.end)}, with ${usd(before.v)}.`, n: unitNote(x) } },
    lay(x, out, hue) { const q = leads(x).odd[0], cc = q.cc, p = monthPicture(x, out, hue, c => c == cc ? MARK : MUTE, [[MARK, x.D.countries.find(c => c.cc == cc).name], [MUTE, 'All other countries']], { end: q.end, s: `${usd(q.v)} in ${x.D.countries.find(c => c.cc == cc).name}` }); this.unit = p.s.unit; return p.L } };

  const eu = { id: 'eu', drift: .4,
    ok: x => monthRows(x).some(q => q.end > EU_STOP) && monthRows(x).some(q => q.end < EU_STOP) && (x.sel < 0 || EU.has(x.D.countries[x.sel].cc)),
    text(x) { const r = monthRows(x).filter(q => q.end < EU_STOP).slice(-12), v = r.reduce((s, q) => s + (x.sel >= 0 ? q.v : sumM(q.m, cc => EU.has(cc))), 0), t = r.reduce((s, q) => s + sumM(q.m, () => true), 0);
      return { h: `In October 2025, ${x.sel >= 0 ? nameIn(x.D.countries[x.sel]) : 'the EU'} went dark`, s: `Meta stopped accepting political and issue ads in the EU on 6 October 2025. In the ${r.length} months before, advertisers ${x.sel >= 0 ? 'here' : 'there'} had spent ${usd(v)}${x.sel < 0 ? `, or ${pcw(v / t)} of the world’s total` : ''}. Since then the reports are empty.`, n: unitNote(x) } },
    lay(x, out, hue) { const p = monthPicture(x, out, hue, cc => EU.has(cc) ? MARK : MUTE, [[MARK, 'EU countries'], [MUTE, 'Everywhere else']], { end: EU_STOP, t: 'EU ads end', s: F.dmy2(EU_STOP) }); this.unit = p.s.unit; return p.L } };

  const linked = x => { const g = new Map(); if (x.info) for (let i = 0; i < x.N; i++) { const p = x.Pt.p[i]; if (p) (g.get(p) ?? g.set(p, []).get(p)).push(i) } return [...g.values()] };
  const everywhere = { id: 'everywhere', globe: true, world: true,
    ok: x => x.info && x.sel < 0 && linked(x).filter(l => l.length >= 20).length > 2,
    text(x) { const w = linked(x).filter(q => q.length >= 20).sort((a, b) => b.length - a.length || money(x, b) - money(x, a)), u = w.reduce((s, q) => s + money(x, q), 0), top = w.filter(q => money(x, q) >= NAMED || x.Pt.k[q[0]] != 5 && x.Pt.k[q[0]] != 9).slice(0, 3);
      return { h: `${cap(count(w.length, 'page'))} advertise in 20 countries or more`, s: `Only their dots stay lit. ${top.length == 3 ? `Among those reaching furthest are ${list(top.map(q => `${x.nm(q[0])} (${q.length} countries)`))}. ` : ''}Reach is cheap: together these pages spent ${usd(u)}, ${pcw(u / x.D.world.u)} of the total.`, n: 'A few dollars are enough to show up in a country’s report.' } },
    lay(x, out, hue) { const on = new Set(linked(x).filter(l => l.length >= 20).flat()); for (let i = 0; i < x.N; i++) { S.put(out, i, 0, 0, on.has(i) ? Math.max(4.5, x.size[i]) : 1.1, on.has(i) ? .95 : .1); if (on.has(i)) hue[i * 2] = MARK } return [] } };

  const end = (id, h, s) => ({ id, globe: true, world: true, end: true, text: x => ({ h: typeof h == 'function' ? h(x) : h, s: typeof s == 'function' ? s(x) : s, n: '' }), lay: (x, out) => globe(x, out) });
  const TURN = x => x.sel >= 0 ? `This was the story of ${nameIn(x.D.countries[x.sel])}.${x.cut ? ' It is shorter than the one about the world, because some steps need more data than there is here.' : ''} Pick another country, or other dates, and it is written again from their numbers.` : 'Pick a country, and this story is written again from its numbers. The same goes for the dates. Or search for one advertiser and follow its dot through every step.';

  /* ---------- Advertisers ---------- */
  const amounts = { id: 'amounts', world: true, drift: .4,
    text(x) { const l = x.ents, s = l.filter(e => e.small).length, m = l.filter(e => e.u >= 1e5).length; if (!l.length) return few(x, 0, 'reports');
      return { h: `${cap(pcw(s / l.length))} of advertisers${x.inn} spent too little for Meta to say how much`, s: `Their reports only read “100 or less” in local currency, so they sit in the left-hand column. Everyone else is placed by dollars spent, ${x.per.label}.${m ? ` ${cap(count(m, 'advertiser'))} spent $100,000 or more.` : ''}`, n: 'Each step to the right is a hundred times more spending. An advertiser in five countries has five dots, but is counted once. Venezuela is left out: its old currency has no reliable exchange rate.' } },
    lay(x, out) {
      const { Pt } = x, n = x.small ? 11 : 17, order = big(x), rows = order.slice(0, n), row = new Map(rows.map((c, k) => [c, k])), b = x.box, tight = b.x1 - b.x0 < 560, nameW = tight ? 92 : 170;
      const x0 = b.x0 + nameW, x1 = b.x1 - 8, band = (x1 - x0) * .16, y0 = b.y0 + 26, hh = (b.y1 - y0) / (n + 1), top = Math.max(4, Math.log10(Math.max(1, Pt.u[0])) + .12), lx = u => x0 + band + 16 + (x1 - x0 - band - 16) * Math.log10(Math.max(u, 1)) / top;
      for (let i = 0; i < x.N; i++) { if (Pt.kind[i] == 2) continue; const r = row.get(Pt.c[i]) ?? n, s = x.seed[i], j = ((s * 7919 % 1) + (s * 104729 % 1) + (s * 1299709 % 1)) / 3 - .5;
        S.put(out, i, Pt.kind[i] ? x0 + (s * 15485863 % 1) * band : lx(Pt.u[i]), y0 + hh * (r + .5 + j * 1.05), x.size[i] * (x.small ? .8 : 1), .55) }
      const L = [1, 100, 1e4, 1e6, 1e8].filter(v => Math.log10(v) <= top).flatMap(v => [{ x: lx(v), y: y0, h: b.y1 - y0, line: true }, { x: lx(v), y: b.y0, s: v < 1e3 ? '$' + v : usd(v).replace('.0', ''), a: 'c' }]);
      L.push({ x: x0 + band / 2, y: b.y0, s: tight ? '≤100' : '“100 or less”', a: 'c' });
      const rest = order.slice(n), ru = rest.reduce((s, i) => s + x.D.countries[i].u, 0);
      [...rows.map(i => [x.D.countries[i].name, x.D.countries[i].u]), ...(rest.length ? [[`${rest.length} others`, ru]] : [])].forEach((r, k) => L.push({ x: b.x0, y: y0 + hh * (k + .5) - 9, t: r[0], s: tight ? '' : usd(r[1]), a: 'row', w: nameW - 14 }));
      return L } };

  const known = x => x.info ? x.who.filter(i => x.Pt.f[i] >= 0 || x.Pt.b[i] >= 0) : [];
  const infoNote = x => { const k = known(x); return `Page info exists for ${pcw(share(uniq(x, k), x.ents.length))} of these advertisers, who paid ${pcw(share(money(x, k), money(x, x.who)))} of the money. Some of it dates from May 2025.` };
  const followers = { id: 'followers', drift: .4,
    ok: x => x.info,
    text(x) { const { Pt } = x, k = x.who.filter(i => Pt.f[i] >= 0), lo = k.filter(i => Pt.f[i] < 1000), hi = k.filter(i => Pt.f[i] >= 1e6), t = named(x, lo); if (k.length < 20 || !lo.length) return few(x, k.length, 'a known number of followers');
      const lu = money(x, lo), hu = money(x, hi);
      return { h: hi.length && lu > hu ? `Pages with under 1,000 followers outspent those with over a million` : `You don’t need followers to spend money`, s: `${cap(count(uniq(x, lo), 'page'))}${x.inn} with fewer than 1,000 followers spent ${usd(lu)}.${t !== undefined ? ` ${x.nm(t)} stands out: about ${num(Pt.f[t])} followers, ${usd(Pt.u[t])} in ads.` : ''}${hi.length ? ` The ${count(uniq(x, hi), 'page')} with a million or more spent ${usd(hu)}.` : ''}`, n: infoNote(x) } },
    lay(x, out, hue) { const { Pt } = x, b = x.box, x0 = b.x0 + 46, y1 = b.y1 - 40, top = Math.max(4, Math.log10(Math.max(1, Pt.u[x.who[0]] || 1)) + .15), fx = f => x0 + (b.x1 - 12 - x0) * Math.min(1, Math.log10(Math.max(f, 1)) / 8), uy = u => y1 - (y1 - b.y0 - 14) * Math.log10(Math.max(u, 1)) / top;
      const j = (i, k) => (x.seed[i] * k % 1) - .5;
      for (const i of x.who) { if (Pt.f[i] < 0 || Pt.kind[i]) continue; S.put(out, i, fx(Pt.f[i] * (1 + j(i, 7919) * .09) + j(i, 7919) * 1.5), uy(Pt.u[i]) + j(i, 104729) * 3, x.size[i], .6); if (Pt.f[i] < 1000) hue[i * 2] = MARK }
      const L = [[1, '1'], [100, '100'], [1e4, '10k'], [1e6, '1M'], [1e8, '100M']].flatMap(([v, t]) => [{ x: fx(v), y: b.y0 + 14, h: y1 - b.y0 - 8, line: true }, { x: fx(v), y: y1 + 7, s: t, a: 'c' }]);
      L.push({ x: (x0 + b.x1) / 2, y: y1 + 23, t: 'Followers', a: 'c' }, { x: b.x0, y: b.y0 - 6, t: 'Spending', a: 'l' });
      for (const v of [1, 100, 1e4, 1e6, 1e8]) if (Math.log10(v) <= top) L.push({ x: x0 - 8, y: uy(v) - 9, s: v < 1e3 ? '$' + v : usd(v).replace('.0', ''), a: 'r' });
      return L } };

  const year = x => i => x.Pt.b[i] < 0 ? -1 : 2004 + Math.floor(x.Pt.b[i] / 12);
  const age = { id: 'age', ok: x => x.info,
    text(x) { const y = year(x), k = x.who.filter(i => y(i) > 0), u = money(x, k), o = k.filter(i => y(i) < 2012), now = +x.per.to.slice(0, 4), fresh = k.filter(i => y(i) == now); if (k.length < 20) return few(x, k.length, 'a page with a known age');
      const a = uniq(x, o) / uniq(x, k), m = share(money(x, o), u);
      return { h: m > a * 1.3 ? `The oldest pages${x.inn} have the money` : `New pages${x.inn} keep up with old ones`, s: `Each column is a year in which pages were created. Pages from before 2012 are ${pcw(a)} of advertisers and ${pcw(m)} of spending.${fresh.length ? ` ${cap(count(uniq(x, fresh), 'page'))} only started in ${now}, and spent ${usd(money(x, fresh))}.` : ''}`, n: infoNote(x) } },
    lay(x, out, hue) { const y = year(x), now = +x.per.to.slice(0, 4), g = by(x, i => y(i) - 2007, now - 2006), b = { ...x.box, y0: x.box.y0 + 24, y1: x.box.y1 - 24 }, c = S.columns(g, ds(x), b, out);
      g.forEach((ids, k) => k < 5 && paint(hue, ids, MARK));
      const L = c.flatMap((q, k) => (x.small ? k % 4 == 0 : k % 2 == 0) ? [{ x: q.x, y: b.y1 + 5, s: 2007 + k, a: 'c' }] : []), top = c.reduce((a, q, k) => q.top < c[a].top ? k : a, 0);
      L.push({ x: Math.max(c[top].x, x.box.x0 + 40), y: c[top].top - 22, t: usd(money(x, g[top])), a: 'c' });
      return L } };

  const renames = { id: 'renames', ok: x => x.info,
    text(x) { const { Pt } = x, k = x.who.filter(i => Pt.r[i] >= 0), some = k.filter(i => Pt.r[i] > 0), many = k.filter(i => Pt.r[i] >= 5), top = named(x, many); if (k.length < 20) return few(x, k.length, 'a page with a known history');
      return { h: `${cap(pcw(uniq(x, some) / uniq(x, k)))} of pages${x.inn} used to have another name`, s: `Facebook lists every change of name. ${many.length ? `${cap(count(uniq(x, many), 'page'))} changed it five times or more.${top !== undefined ? ` The biggest spender among them, ${x.nm(top)}, did so ${count(Pt.r[top], 'time')}.` : ''}` : 'Nobody here changed it five times or more.'} The money mostly sits with stable names: pages with at most one change paid ${pcw(share(money(x, k.filter(i => Pt.r[i] < 2)), money(x, k)))} of it.`, n: infoNote(x) } },
    lay(x, out, hue) { const g = by(x, i => x.Pt.r[i] < 0 ? -1 : Math.min(5, x.Pt.r[i]), 6);
      return clusters(x, out, hue, g.map((ids, k) => ({ ids, name: k == 0 ? 'Never renamed' : k == 5 ? 'Five times or more' : k == 1 ? 'Once' : k == 2 ? 'Twice' : `${cap(count(k, 'time'))}`, sub: `${num(uniq(x, ids))} pages, ${usd(money(x, ids))}`, hue: k == 5 ? MARK : INK }))) } };

  const kinds = { id: 'kinds', ok: x => x.info,
    text(x) { const g = by(x, i => +x.Pt.k[i], 7), n = g.reduce((s, l) => s + l.length, 0), u = g.reduce((s, l) => s + money(x, l), 0); if (n < 20 || !u) return few(x, n, 'a known page type');
      const m = g.map((l, k) => k).sort((a, b) => money(x, g[b]) - money(x, g[a])), c = g.map((l, k) => k).sort((a, b) => uniq(x, g[b]) - uniq(x, g[a])), pol = [...g[0], ...g[1]];
      return { h: `${PLURAL(m[0])} pay the most${x.inn}`, s: `Pages describe themselves, and that sorts the dots here. ${PLURAL(m[0])} account for ${pcw(money(x, g[m[0]]) / u)} of spending${c[0] == m[0] ? ' and are also the largest group' : `, but ${PLURAL(c[0]).toLowerCase()} are the largest group`}. Politicians and parties together paid ${pcw(money(x, pol) / u)}.`, n: `Over 500 page types are grouped into seven. ${infoNote(x)}` } },
    lay(x, out, hue) { const g = by(x, i => +x.Pt.k[i], 7); return clusters(x, out, hue, g.map((ids, k) => ({ ids, name: KIND[k], sub: `${num(uniq(x, ids))} pages, ${usd(money(x, ids))}`, hue: k < 2 ? BLUE : k == 2 ? GREEN : INK }))) } };

  const blue = { id: 'blue', ok: x => x.info,
    text(x) { const g = by(x, i => +x.Pt.v[i], 2), n = g[0].length + g[1].length, u = money(x, g[0]) + money(x, g[1]); if (n < 20 || !g[1].length || !u) return few(x, g[1].length, 'a blue tick');
      const a = uniq(x, g[1]) / uniq(x, g.flat()), m = money(x, g[1]) / u;
      return { h: `${cap(pcw(a))} of pages${x.inn} have a blue tick. They pay ${pcw(m)} of the money`, s: `Facebook gives the tick to accounts it has verified. The biggest spender without one is ${x.nm(g[0][0])}, with ${usd(x.Pt.u[g[0][0]])}.`, n: infoNote(x) } },
    lay(x, out, hue) { const g = by(x, i => +x.Pt.v[i], 2); return clusters(x, out, hue, [{ ids: g[1], name: 'Blue tick', sub: `${num(uniq(x, g[1]))} pages, ${usd(money(x, g[1]))}`, hue: BLUE }, { ids: g[0], name: 'No tick', sub: `${num(uniq(x, g[0]))} pages, ${usd(money(x, g[0]))}` }]) } };

  const bare = { id: 'disclaimer', ok: x => x.Pt.bare.some(v => v != 9),
    counts(x) { const c = { never: 0, some: 0, always: 0 }; for (const e of x.ents) { const v = e.all.map(i => x.Pt.bare[i]).filter(q => q != 9); if (v.length) c[v.every(q => q == 2) ? 'never' : v.every(q => q == 0) ? 'always' : 'some']++ } return c },
    text(x) { const g = by(x, i => x.Pt.bare[i], 3), n = g[0].length + g[1].length + g[2].length, u = g.reduce((s, l) => s + money(x, l), 0); if (n < 20) return few(x, n, 'a known disclaimer');
      const q = this.counts(x), a = q.never / (q.never + q.some + q.always), C = x.D.countries, t = new Map(); if (x.sel < 0) for (let i = 0; i < x.N; i++) { const q = t.get(x.Pt.c[i]) ?? t.set(x.Pt.c[i], [0, 0]).get(x.Pt.c[i]); q[1]++; if (x.Pt.bare[i] == 2) q[0]++ }
      const r = [...t].filter(([, q]) => q[1] >= 400).map(([c, q]) => [c, q[0] / q[1]]).sort((p, q) => q[1] - p[1]);
      return { h: `${cap(pcw(a))} of advertisers${x.inn} never said who paid`, s: `Meta files all of their ads under “ran without a disclaimer”.${u ? ` They are mostly small: together ${pcw(share(money(x, g[2]), u))} of the money.` : g[2].every(i => x.Pt.kind[i] == 1) ? ' All of them spent very little.' : ''}${q.some ? ` Another ${count(q.some, 'advertiser')} left it out on some ads.` : ''}${r.length > 5 ? ` The share runs from ${pcw(r[r.length - 1][1])} in ${nameIn(C[r[r.length - 1][0]])} to ${pcw(r[0][1])} in ${nameIn(C[r[0][0]])}.` : ''}`, n: `Meta requires a “paid for by” line on political and issue ads.${r.length > 5 ? ' The country comparison only uses countries with at least 400 advertisers.' : ''}` } },
    lay(x, out, hue) { const g = by(x, i => x.Pt.bare[i], 3); return clusters(x, out, hue, ['Always named who paid', 'Left it out sometimes', 'Never named who paid'].map((name, k) => ({ ids: g[k], name, sub: pair(x, g[k]), hue: [INK, ORANGE, MARK][k] }))) } };

  /* ---------- Targeting ---------- */
  const aimNote = x => { const none = x.who.filter(i => x.Pt.g[i] == 4); return `From ${x.per.snaps.length > 1 ? `${x.per.snaps.length} sets of 30-day targeting files, the latest of` : 'the 30-day targeting files of'} ${F.dmy2(x.per.snaps[0])}. Amounts are everything an advertiser spent. Advertisers without a targeting record are left out: ${pcw(share(money(x, none), money(x, x.who)))} of spending.` };
  const has = (x, k) => x.per.snaps.length && x.aimed;
  const pair = (x, ids) => `${num(uniq(x, ids))} advertisers, ${usd(money(x, ids))}`;
  const methods = { id: 'methods', world: false,
    text(x) { if (!x.per.snaps.length) return { h: 'No targeting files for this period', s: 'The archive has spending for these dates, but no targeting files close to them. Try later dates.', n: '' };
      const g = by(x, i => x.Pt.g[i], 4), all = g.flat(), a = share(uniq(x, g[0]), uniq(x, all)), b = share(money(x, g[0]), money(x, all)); if (all.length < 20) return few(x, all.length, 'a targeting record');
      return { h: `${cap(pcw(a))} of advertisers${x.inn} use lookalike audiences${money(x, all) ? `. They account for ${pcw(b)} of spending` : ''}`, s: `A lookalike audience is a list of strangers whom Meta finds similar to people the advertiser already knows. Each dot sits under the most data-driven method that advertiser used, ${x.per.label}.`, n: aimNote(x) } },
    lay(x, out, hue) { const g = by(x, i => x.Pt.g[i], 4); return x.per.snaps.length ? clusters(x, out, hue, g.map((ids, k) => ({ ids, name: METHOD[k], sub: pair(x, ids), hue: [BLUE, ORANGE, GREEN, MUTE][k] }))) : [] } };

  // A ratio needs enough advertisers and enough money on both sides.
  const solid = (x, ids) => uniq(x, ids) >= 5 && money(x, ids) >= 1000;
  const gender = { id: 'gender', ok: x => has(x),
    text(x) { const [all, w, m] = by(x, i => x.Pt.s[i], 3), wu = money(x, w), mu = money(x, m), n = all.length + w.length + m.length; if (n < 20 || !solid(x, w) || !solid(x, m)) return few(x, w.length + m.length, 'ads for one gender only');
      const f = wu >= mu, r = times(share(Math.max(wu, mu), Math.min(wu, mu)) || 0);
      return { h: r ? `Advertisers who focus on ${f ? 'women' : 'men'}${x.inn} spend ${r} as much as those who focus on ${f ? 'men' : 'women'}` : `Focusing on women or on men${x.inn}: about the same money`, s: `${cap(count(uniq(x, w), 'advertiser'))} aimed at least half of their spending at women alone, ${num(uniq(x, m))} at men alone.${named(x, w) !== undefined && named(x, m) !== undefined ? ` The biggest are ${x.nm(w[0])} for women and ${x.nm(m[0])} for men.` : ''} ${cap(pcw(uniq(x, all) / uniq(x, [...all, ...w, ...m])))} mostly address everyone.`, n: aimNote(x) } },
    lay(x, out, hue) { const [a, w, m] = by(x, i => x.Pt.s[i], 3); return clusters(x, out, hue, [{ ids: a, name: 'Everyone', sub: pair(x, a), hue: MUTE }, { ids: w, name: 'Women only', sub: pair(x, w), hue: MARK }, { ids: m, name: 'Men only', sub: pair(x, m), hue: BLUE }]) } };

  const ages = { id: 'ages', ok: x => has(x),
    text(x) { const [all, y, o, cut] = by(x, i => +x.Pt.o[i], 4), yu = money(x, y), ou = money(x, o), n = all.length + y.length + o.length + cut.length; if (n < 20 || !solid(x, y) || !solid(x, o)) return few(x, y.length + o.length, 'ads for young or old people only');
      const old = ou >= yu, r = times(share(Math.max(ou, yu), Math.min(ou, yu)) || 0);
      return { h: r ? `Advertisers who skip the ${old ? 'young' : 'old'}${x.inn} spend ${r} as much as those who skip the ${old ? 'old' : 'young'}` : `Skipping the young or the old${x.inn}: about the same money`, s: `${cap(count(uniq(x, o), 'advertiser'))} showed their ads to nobody under 45 and spent ${usd(ou)}. ${cap(count(uniq(x, y), 'advertiser'))} showed them to nobody over 44 and spent ${usd(yu)}.${named(x, o) !== undefined && named(x, y) !== undefined ? ` The largest of them are ${x.nm(o[0])} for older and ${x.nm(y[0])} for younger people.` : ''}`, n: `Age limits count if they cover at least half of an advertiser’s spending. ${aimNote(x)}` } },
    lay(x, out, hue) { const [a, y, o, c] = by(x, i => +x.Pt.o[i], 4); return clusters(x, out, hue, [{ ids: a, name: 'All adults', sub: pair(x, a), hue: MUTE }, { ids: c, name: 'Other age limits', sub: pair(x, c), hue: INK }, { ids: o, name: 'Nobody under 45', sub: pair(x, o), hue: ORANGE }, { ids: y, name: 'Nobody over 44', sub: pair(x, y), hue: GREEN }]) } };

  const places = { id: 'places', ok: x => has(x),
    text(x) { const g = by(x, i => +x.Pt.l[i], 4), u = g.reduce((s, l) => s + money(x, l), 0), n = g.reduce((s, l) => s + l.length, 0); if (n < 20 || !u) return few(x, n, 'a known target area');
      const near = [...g[2], ...g[3]], z = x.zips.map(([id, k]) => [x.at.get(id), k]).find(([i]) => i !== undefined && (x.sel < 0 || x.Pt.c[i] == x.sel));
      return { h: `${cap(pcw(money(x, near) / u))} of the money${x.inn} comes from advertisers who aim at towns or postcodes`, s: `Each advertiser sits at the finest level it used, from whole countries down to single postcodes. ${g[3].length ? `${cap(count(uniq(x, g[3]), 'advertiser'))} went down to postcodes.` : 'Nobody here went down to postcodes.'}${z ? ` ${x.nm(z[0])} listed ${num(z[1])} of them.` : ''}`, n: aimNote(x) } },
    lay(x, out, hue) { const g = by(x, i => +x.Pt.l[i], 4); return clusters(x, out, hue, ['Whole countries', 'Regions or states', 'Towns', 'Postcodes'].map((name, k) => ({ ids: g[k], name, sub: pair(x, g[k]), hue: [MUTE, INK, GREEN, MARK][k] }))) } };

  const keepout = { id: 'keepout', ok: x => has(x),
    text(x) { const g = by(x, i => +x.Pt.x_[i], 4), all = g.flat(), out = [...g[1], ...g[2], ...g[3]], n = all.length; if (n < 20 || !out.length) return few(x, out.length, 'excluded anyone');
      const m = share(money(x, out), money(x, all)), l = [...g[1], ...g[3]];
      return { h: `${cap(pcw(m))} of the money${x.inn} comes from advertisers who shut people out`, s: `Targeting also works in reverse. ${cap(count(uniq(x, l), 'advertiser'))} excluded people on a list of their own, for example those who already signed up. ${cap(count(uniq(x, [...g[2], ...g[3]]), 'advertiser'))} excluded places. Together they are only ${pcw(uniq(x, out) / uniq(x, all))} of advertisers.`, n: `The files do not say who is on such a list. ${aimNote(x)}` } },
    lay(x, out, hue) { const g = by(x, i => +x.Pt.x_[i], 4); return clusters(x, out, hue, ['Nobody shut out', 'Own lists', 'Places', 'Lists and places'].map((name, k) => ({ ids: g[k], name, sub: pair(x, g[k]), hue: [MUTE, ORANGE, BLUE, MARK][k] }))) } };

  const interests = { id: 'interests', ok: x => has(x) && x.cloud.length > 4,
    groups(x) { const g = by(x, i => x.Pt.h[i], x.cloud.length), o = g.map((ids, k) => ({ ids, name: x.cloud[k], u: money(x, ids) })).filter(q => q.ids.length).sort((a, b) => b.u - a.u), n = x.small ? 8 : 20, r = o.slice(n);
      return { o, shown: [...o.slice(0, n), ...(r.length ? [{ ids: r.flatMap(q => q.ids), name: `${r.length} more`, u: r.reduce((s, q) => s + q.u, 0) }] : [])] } },
    text(x) { const { o } = this.groups(x), n = o.reduce((s, q) => s + q.ids.length, 0), any = uniq(x, x.who.filter(i => x.Pt.g[i] < 4)); if (n < 20) return few(x, n, 'a common interest in their targeting');
      const c = [...o].sort((a, b) => uniq(x, b.ids) - uniq(x, a.ids))[0];
      return { h: `“${o[0].name}” is the interest with the most money behind it${x.inn}`, s: `${cap(pcw(uniq(x, o.flatMap(q => q.ids)) / any))} of advertisers steer at least some ads by one of the ${x.cloud.length} interests and traits on which advertisers spend most. Each dot sits with the one behind most of its spending. ${c == o[0] ? 'It is also the most common choice.' : `“${c.name}” is the most common choice, with ${num(uniq(x, c.ids))} advertisers.`}`, n: aimNote(x) } },
    lay(x, out, hue) { return clusters(x, out, hue, this.groups(x).shown.map((q, k) => ({ ...q, hue: k ? GREEN : MARK }))) } };

  /* ---------- Pipeline ---------- */
  const WIN = ['last_7_days', 'last_30_days', 'last_90_days'], WN = ['7-day files', '30-day files', '90-day files'], HUE = [INK, BLUE, ORANGE];
  const perMonth = x => { const m = new Map(), next = q => { const [y, k] = q.split('-').map(Number); return k == 12 ? `${y + 1}-01` : `${y}-${String(k + 1).padStart(2, '0')}` };
    for (const cc in x.health.files) { if (x.sel >= 0 && cc != x.D.countries[x.sel].cc) continue; WIN.forEach((w, k) => { for (const [a, z] of x.health.files[cc][w]?.r || []) for (let q = a.slice(0, 7); q <= z.slice(0, 7); q = next(q)) { const from = a > q + '-01' ? a : q + '-01', last = Period.addDays(next(q) + '-01', -1), to = z < last ? z : last; (m.get(q) ?? m.set(q, [0, 0, 0]).get(q))[k] += Period.between(from, to) + 1 } }) }
    if (!m.size) return []; const o = []; for (let q = [...m.keys()].sort()[0], e = [...m.keys()].sort().pop(); q <= e; q = next(q)) o.push([q, m.get(q) || [0, 0, 0]]);
    const all = q => q[1][0] + q[1][1] + q[1][2], top = Math.max(...o.map(all)); while (all(o[0]) < top * .05) o.shift(); return o };
  const growth = { id: 'growth', drift: .4, ok: x => perMonth(x).length > 2,
    text(x) { const r = perMonth(x), n = r.reduce((s, q) => s + q[1][0] + q[1][1] + q[1][2], 0), u = this.unit;
      return { h: x.sel >= 0 ? `${num(n)} files about ${nameIn(x.D.countries[x.sel])}` : `${num(n)} files, and more every day`, s: `Every number in these stories comes out of small files, one per country and day, that scrapers have collected since ${F.my(r[0][0] + '-01')}. Each column is a month. The three colours are the three spans that Meta reports on.`, n: `${u ? `Each dot is ${u == 1 ? 'one file' : `${num(u)} files`}. ` : ''}These are the targeting files. The archive also holds ${num(x.health.archive.reports)} spending reports.` } },
    lay(x, out, hue) { const r = perMonth(x), b = { ...x.box, y0: x.box.y0 + 64, y1: x.box.y1 - 24 }, s = S.stack(r.map(q => ({ parts: q[1].map((v, k) => ({ v, hue: HUE[k] })) })), x.shuffle, b, out, hue); this.unit = s.unit;
      const L = WN.map((t, k) => ({ x: x.box.x0, y: x.box.y0 + k * 19, t, a: 'l', c: HUE[k] })); r.forEach((q, k) => (q[0].endsWith('-01') || !k && r.length < 14) && L.push({ x: s.cols[k].x, y: b.y1 + 5, s: q[0].slice(0, 4), a: 'c' })); return L } };

  function grid(x, out, hue, mark) {
    const D = x.D, { act, late } = D.status, rows = [...act, ...late], b = x.box, gap = x.small ? 10 : 26, right = x.small ? 0 : 110, pw = (b.x1 - b.x0 - right - gap * 2) / 3, days = Math.min(D.days.length, Math.floor(pw / 2.5)), dx = pw / days, y0 = b.y0 + 42, g1 = 9, dy = (b.y1 - y0 - g1) / rows.length, cut = D.days.length - days;
    const yy = r => y0 + (r + .5) * dy + (r >= act.length ? g1 : 0), cell = Math.max(1.1, Math.min(dx * .82, dy * .82, 4)), cells = []; let n = 0;
    for (let w = 0; w < 3; w++) rows.forEach((c, r) => { const f = D.files[c]?.[WIN[w]]?.b; if (f) for (let d = cut; d < f.length; d++) if (f[d] != '0' && n < x.shuffle.length) { const i = x.shuffle[n++]; S.put(out, i, b.x0 + w * (pw + gap) + (d - cut + .5) * dx, yy(r), cell, .9); hue[i * 2] = INK; hue[i * 2 + 1] = c; cells[i] = [w, r, d, c] } });
    const L = []; WN.forEach((t, w) => { const X = b.x0 + w * (pw + gap); L.push({ x: X, y: b.y0, t, a: 'l' }, { x: X, y: b.y0 + 19, s: F.dm(D.days[cut]), a: 'l' }); if (!x.small) L.push({ x: X + pw, y: b.y0 + 19, s: F.dm(D.days[D.days.length - 1]), a: 'r' }) });
    if (!x.small) { const X = b.x1 - right + 14; L.push({ x: X, y: yy(act.length / 2) - 18, t: `${act.length} countries`, s: 'collected daily', a: 'l' }); if (late.length) L.push({ x: X, y: yy(act.length + late.length / 2) - 17, t: `${late.length} countries`, s: 'paused', a: 'l', c: mark ? MARK : undefined }) }
    if (mark && late.length) for (let w = 0; w < 3; w++) L.push({ x: b.x0 + w * (pw + gap), y: yy(act.length) - dy / 2, h: late.length * dy, w: pw, box: true });
    return { L, cells };
  }
  const daily = { id: 'daily', world: true, drift: 0,
    text(x) { const s = x.D.status, D = x.D, n = s.act.length - s.behind.length;
      return { h: `${n == s.act.length ? `All ${n}` : `${n} of ${s.act.length}`} countries are up to date`, s: `Now every dot is one daily targeting file: a row per country, a column per day. Gaps are days without data. ${D.empty.length ? `Missing worldwide: ${x.listDays(D.empty)}.` : 'No day in this period is missing everywhere.'}`, n: 'The strip covers the chosen dates, and at least 30 days.' } },
    lay(x, out, hue) { const g = grid(x, out, hue); this.cells = g.cells; return g.L } };
  const paused = { id: 'paused', world: true, drift: 0, ok: x => x.D.status.late.length > 3,
    text(x) { const l = x.D.status.late, e = l.filter(i => EU.has(x.D.countries[i].cc)).length;
      return { h: `${num(l.length)} countries have gone quiet`, s: `The framed rows used to fill up like the others. ${e ? `${e == l.length && e > 1 ? 'All of them are EU countries and territories' : cap(count(e, 'of them is an EU country or territory', 'of them are EU countries and territories'))}, where Meta ended political ads in October 2025.` : ''} The scrapers skip them, and would pick them up again if reports came back.`, n: '' } },
    lay(x, out, hue) { const g = grid(x, out, hue, true); this.cells = g.cells; return g.L } };
  const coverage = { id: 'coverage', ok: x => x.info,
    text(x) { const k = known(x), kn = uniq(x, k), un = x.ents.length - kn, a = share(kn, x.ents.length), m = share(money(x, k), money(x, x.who));
      return { h: `Facebook’s own page info covers ${pcw(m)} of the money${x.inn}`, s: `The dots turn back into advertisers. For ${pcw(a)} of them the archive also knows followers, page age, old names and page type. The rest are mostly small: the unknown ones spent ${usd(share(money(x, x.who) - money(x, k), un))} on average, the known ones ${usd(share(money(x, k), kn))}.`, n: 'Page info is collected every day for a few thousand pages. The bulk is one large collection from May 2025, so newer pages are often missing.' } },
    lay(x, out, hue) { const k = new Set(known(x)), g = by(x, i => k.has(i) ? 0 : 1, 2); return clusters(x, out, hue, [{ ids: g[0], name: 'Page info known', sub: pair(x, g[0]), hue: GREEN }, { ids: g[1], name: 'Unknown', sub: pair(x, g[1]), hue: MUTE }]) } };

  // The steps that can be told now. Steps with too little data are left out, the first one always stays.
  const MONEYLESS = new Set(['map', 'countries', 'person', 'amounts', 'disclaimer', 'growth', 'daily', 'paused', 'eu', 'months']);
  const steps = (x, name) => { const poor = x.sel >= 0 && x.D.countries[x.sel].u < 1000;
    return Stories[name].filter((s, k) => !k || s.end || (!s.ok || s.ok(x)) && !(poor && !MONEYLESS.has(s.id)) && !s.text(x).thin) };

  const Stories = {
    spend: [map, countries, person, onePercent, ten, months, overtake, eu, everywhere, end('end1', 'Back on the map, it’s your turn', TURN)],
    advertisers: [amounts, followers, age, renames, kinds, blue, bare, end('end2', 'Now look for someone you know', TURN)],
    targeting: [methods, gender, ages, places, keepout, interests, end('end3', 'Who is aiming at your country?', TURN)],
    pipeline: [growth, daily, paused, coverage, end('end4', 'Every dot on this globe came out of those files', TURN)] };
  const api = { Stories, steps, people, uniq, METHOD, KIND, EU, EU_STOP, WN, WIN, nameIn, euNote };
  if (typeof module == 'object' && module.exports) module.exports = api; else root.Scenes = api;
})(globalThis);
