// Makes the two map files the dashboard needs. They only change if the map should look different.
//
//   node dashboard/make_map.mjs <dir with countries-110m.json, countries-50m.json, codes.json> <a r/30/*.json.gz file> <out dir>
//
// The shapes are Natural Earth (npm: world-atlas), codes.json is the country table of world-countries' numeric codes.
// land.json: engraving lines. places.json: every country, with spots inside it to put advertisers on.
import fs from 'node:fs';import path from 'node:path';import zlib from 'node:zlib';
const [W,SAMPLE,OUT]=process.argv.slice(2);const rd=f=>fs.readFileSync(path.join(W,f),'utf8');
let s=7;const rnd=()=>{s|=0;s=s+0x6D2B79F5|0;let t=Math.imul(s^s>>>15,1|s);t=t+Math.imul(t^t>>>7,61|t)^t;return((t^t>>>14)>>>0)/4294967296};
// ---- shapes
const topo=f=>{const T=JSON.parse(rd(f)),{scale:[kx,ky],translate:[tx,ty]}=T.transform;
 const arcs=T.arcs.map(a=>{let x=0,y=0;return a.map(p=>[(x+=p[0])*kx+tx,(y+=p[1])*ky+ty])});
 const ring=ix=>{const o=[];for(const i of ix){const a=i<0?arcs[~i].slice().reverse():arcs[i];o.push(...(o.length?a.slice(1):a))}
  // shapes that cross the date line continue past 180 instead of jumping to -180
  if(o.some((p,k)=>k&&Math.abs(p[0]-o[k-1][0])>180)||(Math.max(...o.map(p=>p[0]))>179.9&&Math.min(...o.map(p=>p[0]))<-179.9))return o.map(([x,y])=>[x<0?x+360:x,y]);return o};
 return T.objects.countries.geometries.map(g=>({id:g.id,name:g.properties.name,polys:(g.type=='Polygon'?[g.arcs]:g.type=='MultiPolygon'?g.arcs:[]).map(p=>p.map(ring))}))};
const codes=JSON.parse(rd('codes.json')),num=Object.fromEntries(codes.map(c=>[c[2],c[0]]));
const iso=g=>g.id?num[g.id]:({Kosovo:'XK'})[g.name];
const G50={};for(const g of topo('countries-50m.json')){const c=iso(g);if(c)(G50[c]??=[]).push(...g.polys)}
const G110=topo('countries-110m.json');
const inP=(x,y,rings)=>{let k=false;for(const r of rings)for(let i=0,j=r.length-1;i<r.length;j=i++){const[a,b]=r[i],[c,d]=r[j];if((b>y)!=(d>y)&&x<(c-a)*(y-b)/(d-b)+a)k=!k}return k};
const box=p=>{let a=1e9,b=1e9,c=-1e9,d=-1e9;for(const[x,y]of p[0]){a=Math.min(a,x);b=Math.min(b,y);c=Math.max(c,x);d=Math.max(d,y)}return[a,b,c,d]};
const area=p=>{let A=0;const r=p[0];for(let i=0,j=r.length-1;i<r.length;j=i++)A+=(r[j][0]-r[i][0])*(Math.sin(r[i][1]*Math.PI/180)+Math.sin(r[j][1]*Math.PI/180));return Math.abs(A)};
// places Natural Earth 50m does not draw separately [lon,lat]
const SPOT={GF:[-53.1,3.9],GP:[-61.5,16.2],MQ:[-61,14.6],RE:[55.5,-21.1],YT:[45.1,-12.8],GI:[-5.35,36.14],TV:[179.2,-8.5],SJ:[16,78],BQ:[-68.3,12.2],TK:[-171.8,-9.2],SX:[-63.05,18.03],MF:[-63.08,18.08],MO:[113.55,22.16],XK:[20.9,42.6]};
const place={};
const placer=cc=>{if(place[cc])return place[cc];const ps=G50[cc];let f;
 if(!ps){const c=SPOT[cc];if(!c)throw Error('no shape '+cc);f=()=>{const a=rnd()*6.283,r=.7*Math.sqrt(rnd());return[c[0]+r*Math.cos(a)/Math.cos(c[1]*.01745),c[1]+r*Math.sin(a)]};f.c=c}
 else{const L=ps.map(p=>({p,b:box(p),a:area(p)})).sort((a,b)=>b.a-a.a),tot=L.reduce((s,x)=>s+x.a,0),M=L[0];const cx=(M.b[0]+M.b[2])/2,cy=(M.b[1]+M.b[3])/2;
  if(tot<.0009)f=()=>{const a=rnd()*6.283,r=.55*Math.sqrt(rnd());return[cx+r*Math.cos(a)/Math.cos(cy*.01745),cy+r*Math.sin(a)]};
  else f=()=>{let k=rnd()*tot,i=0;while(i<L.length-1&&(k-=L[i].a)>0)i++;const{p,b}=L[i],s0=Math.sin(b[1]*Math.PI/180),s1=Math.sin(b[3]*Math.PI/180);for(let n=0;n<400;n++){const x=b[0]+rnd()*(b[2]-b[0]),y=Math.asin(s0+rnd()*(s1-s0))*180/Math.PI;if(inP(x,y,p))return[x,y]}return p[0][0]};
  // visual centre: mean of points in the biggest piece
  let X=0,Y=0,N=0;for(let i=0;i<400;i++){const x=M.b[0]+rnd()*(M.b[2]-M.b[0]),y=M.b[1]+rnd()*(M.b[3]-M.b[1]);if(inP(x,y,M.p)){X+=x;Y+=y;N++}}f.c=N?[X/N,Y/N]:[cx,cy]}
 return place[cc]=f};
// ---- engraving: land hatched with parallels, plus coast and border lines
const hatch=[],polys=G110.filter(g=>g.name!='Antarctica').flatMap(g=>g.polys).map(p=>({p,b:box(p)}));
for(let y=-55.5;y<83.5;y+=.9){const seg=[];for(const{p,b}of polys){if(y<b[1]||y>b[3])continue;const xs=[];for(const r of p)for(let i=0,j=r.length-1;i<r.length;j=i++){const[a,q]=r[i],[c,d]=r[j];if((q>y)!=(d>y))xs.push((c-a)*(y-q)/(d-q)+a)}xs.sort((a,b)=>a-b);for(let i=0;i+1<xs.length;i+=2)seg.push([xs[i],xs[i+1]])}
 seg.sort((a,b)=>a[0]-b[0]);const mer=[];for(const q of seg){const l=mer[mer.length-1];if(l&&q[0]-l[1]<.05)l[1]=Math.max(l[1],q[1]);else mer.push([...q])}
 for(const[a,b]of mer)hatch.push([+a.toFixed(2),+b.toFixed(2),+y.toFixed(1)])}
const T110=JSON.parse(rd('countries-110m.json')),{scale:[kx,ky],translate:[tx,ty]}=T110.transform;
const lines=T110.arcs.map(a=>{let x=0,y=0;return a.flatMap(p=>[+((x+=p[0])*kx+tx).toFixed(2),+((y+=p[1])*ky+ty).toFixed(2)])});
// ---- countries, with more spots where there are more advertisers
const n=JSON.parse(zlib.gunzipSync(fs.readFileSync(SAMPLE))),nm=new Intl.DisplayNames(['en'],{type:'region'});
const all=[...new Set([...Object.keys(n),'HK','KR','VI','WF','XK','YT'])].sort();
const places=all.map(cc=>{const f=placer(cc),k=Math.max(60,Math.min(3500,Math.round((n[cc]?.i.length||0)*.7))),p=[];
 for(let i=0;i<k;i++){const[x,y]=f();p.push(Math.round((x>180?x-360:x)*100),Math.round(y*100))}
 return{cc,name:nm.of(cc),lon:+f.c[0].toFixed(2),lat:+f.c[1].toFixed(2),p}});
const w=(f,o)=>{fs.writeFileSync(path.join(OUT,f),JSON.stringify(o));console.log(f,(fs.statSync(path.join(OUT,f)).size/1e3|0)+' kB')};
w('land.json',{hatch,lines});w('places.json',places);console.log(places.length,'countries');
