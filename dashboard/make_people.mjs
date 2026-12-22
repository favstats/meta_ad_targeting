// Writes people.json: how many people live in each country, for spending per person.
//
//   node dashboard/make_people.mjs
//
// World Bank, SP.POP.TOTL, 2024. It leaves out Taiwan, so that number is Taiwan's own count for the end of 2024.
import fs from 'node:fs';
const read = f => JSON.parse(fs.readFileSync(new URL(f, import.meta.url)));
const rows = (await (await fetch('https://api.worldbank.org/v2/country/all/indicator/SP.POP.TOTL?format=json&per_page=400&date=2024')).json())[1];
const pop = Object.fromEntries(rows.filter(r => r.value).map(r => [r.country.id, r.value]));
pop.TW = 23400220;
const out = Object.fromEntries(read('places.json').filter(p => pop[p.cc]).map(p => [p.cc, pop[p.cc]]));
fs.writeFileSync(new URL('people.json', import.meta.url), JSON.stringify(out));
console.log(Object.keys(out).length, 'countries');
