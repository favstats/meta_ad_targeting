{
const {addDays,between,cover,combine,snapshots}=Period;
const $=s=>document.querySelector(s),root=document.documentElement;
const esc=s=>String(s).replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
const usd=v=>v>=1e9?'$'+(v/1e9).toFixed(1)+'B':v>=1e6?'$'+(v/1e6).toFixed(1)+'M':v>=1e4?'$'+Math.round(v/1e3)+'k':'$'+Math.round(v).toLocaleString('en');
const num=v=>Math.round(v).toLocaleString('en'),pc=v=>v>0&&v<.01?'<1%':Math.round(v*100)+'%';
const dm=d=>new Date(d+'T12:00').toLocaleDateString('en-GB',{day:'numeric',month:'short'}),dmy2=d=>new Date(d+'T12:00').toLocaleDateString('en-GB',{day:'numeric',month:'short',year:'numeric'});
const THE={US:1,GB:1,NL:1,PH:1,AE:1,BS:1,GM:1,CF:1,CD:1,DO:1,MV:1,SB:1,KM:1,MH:1,VI:1,VG:1,KY:1,TC:1,FK:1,FO:1,CK:1},inName=c=>(THE[c.cc]?'the ':'')+c.name;
const EU_STOP='2025-10-06',EU=new Set('AT BE BG HR CY CZ DK EE FI FR DE GR HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE GF GP MQ RE YT MF'.split(' '));
const dmy=d=>new Date(d+'T12:00').toLocaleDateString('en-GB',{day:'numeric',month:'long',year:'numeric'});
const calm=matchMedia('(prefers-reduced-motion:reduce)');
const LENS=['spend','advertisers','targeting','pipeline'],WIN=['last_7_days','last_30_days','last_90_days'],WN=['7-day files','30-day files','90-day files'];
const METHOD=['Lookalike audiences','Custom audiences','Interests','Age, gender and place only','No targeting record'];
const canvas=$('#gl'),stage=$('#stage'),labels=$('#labels'),tip=$('#tip'),side=$('#side');
const gl=canvas.getContext('webgl2',{antialias:true,alpha:true,premultipliedAlpha:true});
let D,Pt,N=0,NP=0,META,HEALTH,PLACES,per=null,W=0,H=0,dpr=1,R=300,cx=0,cy=0,uv,order,cells;
let lens=0,from=4,T=0,queued=-1,sel=-1,selAmt=0,pin=-1,ready=false,dirty=true;
const view={lon:-60,lat:22,z:1,vx:0,vy:0,to:null,tz:1,idle:true};

/* ---------- WebGL ---------- */
const sh=(t,s)=>{const o=gl.createShader(t);gl.shaderSource(o,s);gl.compileShader(o);if(!gl.getShaderParameter(o,gl.COMPILE_STATUS))throw Error(gl.getShaderInfoLog(o));return o};
const prog=(v,f)=>{const p=gl.createProgram();gl.attachShader(p,sh(gl.VERTEX_SHADER,v));gl.attachShader(p,sh(gl.FRAGMENT_SHADER,f));gl.linkProgram(p);if(!gl.getProgramParameter(p,gl.LINK_STATUS))throw Error(gl.getProgramInfoLog(p));
  const u={},n=gl.getProgramParameter(p,gl.ACTIVE_UNIFORMS);for(let i=0;i<n;i++){const k=gl.getActiveUniform(p,i).name;u[k]=gl.getUniformLocation(p,k)}return{p,u}};
const VS=`#version 300 es
precision highp float;
layout(location=0) in vec3 a0;   // place on the unit sphere
layout(location=1) in vec2 a1;   // advertisers view, px (x<0: hidden)
layout(location=2) in vec3 a2;   // targeting view, px + size
layout(location=3) in vec4 a3;   // pipeline view, px + state + country
layout(location=4) in vec4 a4;   // size, method, unused, country
layout(location=5) in float a5;  // seed
layout(location=6) in float a6;  // size in the period shown before
uniform mat3 uM; uniform vec2 uC,uRes; uniform float uG,uR,uZ,uT,uDpr,uCell,uSel,uSelAmt,uPin; uniform int uFrom,uTo; uniform vec3 uPal[6];
out vec4 vCol; out float vPx;
vec4 place(int k){
  float sz=mix(a6,a4.x,uG);
  if(k!=3&&a4.y<0.)return vec4(uC,1.,0.);   // spare points, only used as file marks
  if(k==0){vec3 p=uM*a0;return vec4(uC+vec2(p.x,-p.y)*uR,sz*uZ,smoothstep(0.,.16,p.z)*.8);}
  if(k==1)return vec4(a1,sz,a1.x<0.?0.:.55);
  if(k==2)return vec4(a2,a2.z>0.?.88:0.);
  if(k==3)return vec4(a3.xy,a3.z>1.5?uCell*3.4:uCell,a3.z>.5?.9:0.);
  float t=a5*6.2832*61.,r=uR*(1.12+.26*sin(t*7.02)*cos(t*.131));   // the rosette everything starts from
  return vec4(uC+vec2(cos(t),sin(t))*r,1.3,.55);
}
vec3 hue(int k){
  if(k==0)return uPal[0];
  if(k==2){int g=int(a4.y+.5);return g==0?uPal[1]:g==1?uPal[2]:g==2?uPal[3]:uPal[4];}
  if(k==3)return a3.z>1.5?uPal[5]:uPal[0];
  return uPal[0];
}
float keep(int k){float c=k==3?a3.w:a4.w;return uSel<0.||abs(c-uSel)<.5?1.:mix(1.,k==3?.16:.13,uSelAmt);}
void main(){
  vec4 a=place(uFrom),b=place(uTo);
  if(b.w==0.)b.xy=a.xy; if(a.w==0.)a.xy=b.xy;
  float t=clamp((uT-a5*.45)/.55,0.,1.);t=t<.5?4.*t*t*t:1.-pow(-2.*t+2.,3.)/2.;
  vec2 d=b.xy-a.xy,p=mix(a.xy,b.xy,t)+vec2(-d.y,d.x)*sin(3.14159*t)*.2*(a5-.35);
  float s=mix(a.z,b.z,t),al=mix(a.w*keep(uFrom),b.w*keep(uTo),t);
  vec3 c=mix(hue(uFrom),hue(uTo),t);
  if(float(gl_VertexID)==uPin){c=uPal[5];al=max(al,step(.02,al));s=max(s,9.);}
  float px=max(s*uDpr,1.);
  if(al<.004){gl_Position=vec4(3.,3.,0.,1.);gl_PointSize=1.;return;}
  gl_Position=vec4(p.x/uRes.x*2.-1.,1.-p.y/uRes.y*2.,0.,1.);
  gl_PointSize=px+1.;vPx=px;vCol=vec4(c,al);
}`;
const FS=`#version 300 es
precision highp float; in vec4 vCol; in float vPx; out vec4 o;
void main(){float r=length(gl_PointCoord-.5)*(vPx+1.),e=vPx*.5;float a=vPx<2.2?1.:smoothstep(e+.5,e-.5,r);
 float ring=vPx>9.?mix(1.,.62,smoothstep(e-2.6,e-3.6,r)):1.; a*=vCol.a*ring; o=vec4(vCol.rgb*a,a);}`;
const LV=`#version 300 es
precision highp float; layout(location=0) in vec4 a; uniform mat3 uM; uniform vec2 uC,uRes; uniform float uR,uVis; out float vA;
void main(){vec2 q;if(a.z>1.5){q=uC+a.xy*uR;vA=a.w;}else{vec3 p=uM*a.xyz;q=uC+vec2(p.x,-p.y)*uR;
  float shade=1.-dot(p,normalize(vec3(-.55,.6,.6)));            // light from the upper left, as an engraver cuts it
  vA=smoothstep(0.,.05,p.z)*a.w*(.34+.62*clamp(shade,0.,1.4));}
 vA*=uVis;gl_Position=vec4(q.x/uRes.x*2.-1.,1.-q.y/uRes.y*2.,0.,1.);}`;
const LF=`#version 300 es
precision highp float; in float vA; uniform vec3 uInk; out vec4 o; void main(){o=vec4(uInk*vA,vA);}`;
let dots,ink,vao,lvao,ln=0,buf={};
const unit=(lo,la)=>{lo*=Math.PI/180;la*=Math.PI/180;return[Math.cos(la)*Math.cos(lo),Math.cos(la)*Math.sin(lo),Math.sin(la)]};
const attr=(k,i,n,data)=>{gl.bindVertexArray(vao);buf[k]??=gl.createBuffer();gl.bindBuffer(gl.ARRAY_BUFFER,buf[k]);gl.bufferData(gl.ARRAY_BUFFER,data,gl.STATIC_DRAW);gl.enableVertexAttribArray(i);gl.vertexAttribPointer(i,n,gl.FLOAT,false,0,0)};
function engrave(land){
  const v=[];const seg=(a,b,w)=>v.push(...a,w,...b,w);
  for(const[a,b,y]of land.hatch){const n=Math.max(1,Math.ceil((b-a)/2));for(let i=0;i<n;i++)seg(unit(a+(b-a)*i/n,y),unit(a+(b-a)*(i+1)/n,y),.62)}
  for(const l of land.lines)for(let i=0;i+3<l.length;i+=2){if(Math.abs(l[i]-l[i+2])>180||l[i+1]<-60)continue;seg(unit(l[i],l[i+1]),unit(l[i+2],l[i+3]),.95)}
  const loop=(f,w,n=1440)=>{for(let i=0;i<n;i++){const a=i/n*6.28319,b=(i+1)/n*6.28319,p=f(a),q=f(b);seg([Math.cos(a)*p,Math.sin(a)*p,2],[Math.cos(b)*q,Math.sin(b)*q,2],w)}};
  loop(()=>1.003,.8);for(let k=0;k<6;k++)loop(a=>1.062+.026*Math.sin(36*a+k*1.0472)*(.72+.28*Math.cos(6*a)),.34);
  const f=new Float32Array(v);ln=f.length/4;lvao=gl.createVertexArray();gl.bindVertexArray(lvao);gl.bindBuffer(gl.ARRAY_BUFFER,gl.createBuffer());gl.bufferData(gl.ARRAY_BUFFER,f,gl.STATIC_DRAW);gl.enableVertexAttribArray(0);gl.vertexAttribPointer(0,4,gl.FLOAT,false,0,0);
}
const probe=document.createElement('canvas').getContext('2d',{willReadFrequently:true});
const rgb=k=>{const e=document.createElement('i');e.style.color=`var(--${k})`;document.body.append(e);probe.clearRect(0,0,1,1);probe.fillStyle=getComputedStyle(e).color;probe.fillRect(0,0,1,1);e.remove();return[...probe.getImageData(0,0,1,1).data].slice(0,3).map(x=>x/255)};
let pal=[];const paint=()=>{pal=['ink','la','cu','it','mute','mark'].flatMap(rgb);dirty=true;Ribbon.draw()};
const rot=()=>{const l=view.lon*Math.PI/180,p=view.lat*Math.PI/180,sl=Math.sin(l),cl=Math.cos(l),sp=Math.sin(p),cp=Math.cos(p);return[-sl,cl,0,-sp*cl,-sp*sl,cp,cp*cl,cp*sl,sp]};

/* ---------- Layouts ---------- */
let foot=50,axis=[],groups=[],rowsF=[],grid=null;
const small=()=>W<620;
let texts=[];
function layout(){
  const b=stage.getBoundingClientRect(),moved=b.width!=W||b.height!=H;W=b.width;H=b.height;dpr=Math.min(devicePixelRatio||1,2);const cw=Math.round(W*dpr),ch=Math.round(H*dpr);if(canvas.width!=cw||canvas.height!=ch){canvas.width=cw;canvas.height=ch}
  foot=Math.max(46,b.bottom-$('#note').getBoundingClientRect().top+10);const wide=W>760;
  if(!lens||moved){R=Math.min(W*(wide?.335:.42),H*(wide?.41:.34));cx=wide?W-R*1.1-Math.max(10,(W-R*2.2-330)*.4):W/2;cy=wide?H*.52:Math.min(H-foot-R*1.09,H-R*1.1-62);
    // The ring around the globe reaches 1.09 R. Other views have their own text, so the globe waits for its own.
    const range=document.createRange(),near=(r,m)=>[r.left-b.left-m,r.top-b.top-m,r.right-b.left+m,r.bottom-b.top+m];
    texts=['#head','#sub','#note'].flatMap(s=>{range.selectNodeContents($(s));return[...range.getClientRects()].map(r=>near(r,10))});
    const zoom=$('#zoom').getBoundingClientRect(),c=Place.clearCircle(W,H,zoom.width?[...texts,near(zoom,4)]:texts,{x:cx,y:cy,r:R*1.09});cx=c.x;cy=c.y;R=c.r/1.09}
  if(!D||!gl)return;const L=$('#lead').getBoundingClientRect(),top=Math.max(150,L.bottom-b.top+26);
  layRank(top);layGroups(top);layFiles(top);if(ready){annotate();draw()}dirty=true;
}
function layRank(top){
  const n=small()?12:18,rows=order.filter(i=>D.countries[i].n).slice(0,n),row={};rows.forEach((c,i)=>row[c]=i);
  const x0=small()?126:190,x1=W-30,band=(x1-x0)*.16,y0=top+26,hh=(H-foot-6-y0)/(n+1),top10=Math.max(5,Math.log10(Math.max(1,...Pt.u.slice(0,1)))+.12),lx=u=>x0+band+18+(x1-x0-band-18)*Math.log10(Math.max(u,1))/top10;
  axis={rows,x0,x1,band,y0,hh,lx,top10};const a=new Float32Array(NP*2).fill(-1);
  for(let i=0;i<N;i++){const c=Pt.c[i];if(Pt.kind[i]==2)continue;const r=row[c]??n,s=seed[i],j=((s*7919%1)+(s*104729%1)+(s*1299709%1))/3-.5;
    a[i*2]=Pt.kind[i]?x0+(s*15485863%1)*band:lx(Pt.u[i]);a[i*2+1]=y0+hh*(r+.5+j*1.05)}
  rank=a;attr('rank',1,2,a);
}
let rank,grp,fil,seed,size;
const weight=u=>Math.sqrt(Math.max(0,u)/(5e4*per.n));   // dot size shows spend per day, so periods of any length compare
function layGroups(top){
  const ids=[[],[],[],[]];for(let i=0;i<N;i++)if(Pt.g[i]<4)ids[Pt.g[i]].push(i);   // points arrive sorted by spend
  const ds=i=>.95+58*weight(Pt.u[i]),area=ids.map(l=>l.reduce((s,i)=>s+ds(i)**2*1.32,0)),rad=area.map(a=>Math.sqrt(a/Math.PI));
  const aw=W-32,ah=H-top-foot,lab=66,opt=[...(small()?[]:[[[0,1,2,3]]]),[[0,1],[2,3]]].map(rs=>{const w=Math.max(...rs.map(r=>r.reduce((s,g)=>s+Math.max(rad[g]*2,0),0))),h=rs.reduce((s,r)=>s+Math.max(...r.map(g=>rad[g]*2)),0);return{rs,k:Math.min((aw-28*(rs[0].length-1))/w,(ah-lab*rs.length)/h)}});
  const o=opt.sort((a,b)=>b.k-a.k)[0],k=Math.min(o.k,1.55),a=new Float32Array(NP*3);groups=[];let y=top;
  const used=o.rs.reduce((s,r)=>s+Math.max(...r.map(g=>rad[g]*2))*k+lab,0);y+=Math.max(0,(ah-used)/2);
  for(const r of o.rs){const hh=Math.max(...r.map(g=>rad[g]*2))*k,tw=r.reduce((s,g)=>s+rad[g]*2*k,0),gap=(aw-tw)/r.length;let x=16+gap/2;
    for(const g of r){const q=rad[g]*k,X=x+q,Y=y+lab+hh/2;groups[g]={x:X,y:Y,r:q};x+=q*2+gap;let cum=0,A0=0;ids[g].forEach((i,n)=>{const d=ds(i)*k,A=d*d*1.32;A0||=A;const rr=Math.sqrt(Math.max(0,cum+A*.5-A0*.5)/Math.PI),t=n*2.399963;cum+=A;a[i*3]=X+Math.cos(t)*rr;a[i*3+1]=Y+Math.sin(t)*rr;a[i*3+2]=d})}
    y+=hh+lab}
  grp=a;attr('grp',2,3,a);
}
function layFiles(top){
  const {act,late,off}=D.status;rowsF=[...act,...late,...off];
  const x0=small()?16:24,gap=small()?12:30,pw=(W-x0-(small()?16:126)-gap*2)/3,days=Math.min(D.days.length,Math.floor(pw/2.5)),dx=pw/days,y0=top+44,g1=9,dy=(H-foot-y0-g1*2)/rowsF.length;
  const yy=r=>y0+(r+.5)*dy+(r>=act.length?g1:0)+(r>=act.length+late.length?g1:0);grid={x0,gap,pw,days,dx,dy,y0,act:act.length,eu:late.length,no:off.length,yy};
  const a=new Float32Array(NP*4);cells=[];const cut=D.days.length-days;
  for(let w=0;w<3;w++)rowsF.forEach((c,r)=>{const b=D.files[c]?.[WIN[w]]?.b;if(b)for(let d=cut;d<b.length;d++)if(b[d]!='0')cells.push([w,r,d,c])});
  cells.forEach((q,n)=>{const i=shuffle[n];if(i===undefined)return;a[i*4]=x0+q[0]*(pw+gap)+(q[2]-cut+.5)*dx;a[i*4+1]=yy(q[1]);a[i*4+2]=1;a[i*4+3]=q[3]});
  grid.cell=Math.max(1.1,Math.min(dx*.82,dy*.82,4));grid.off=cut;fil=a;attr('fil',3,4,a);
}
let shuffle;

/* ---------- Labels, headline ---------- */
const act=()=>D.countries.filter(c=>c.n);
let globe=[];
const listDays=(l,max=4)=>{const runs=[];for(const d of l){const q=runs[runs.length-1];if(q&&addDays(q[1],1)==d)q[1]=d;else runs.push([d,d])}
  const t=runs.slice(-max).map(([a,b])=>a==b?dm(a):a.slice(0,7)==b.slice(0,7)?`${+a.slice(8)}–${dm(b)}`:`${dm(a)} – ${dm(b)}`);return(runs.length>max?`${runs.length-max} earlier gaps, `:'')+(t.length>1?t.slice(0,-1).join(', ')+' and '+t[t.length-1]:t[0]||'')};
const euNote=()=>per.from>=EU_STOP?'EU countries are empty because Meta stopped political ads there in October 2025.':per.to>=EU_STOP?'EU countries only count up to October 2025, when Meta stopped political ads there.':'';
function annotate(){
  const l=lens,wd=D.world,A=act();let h='';globe=[];
  stage.classList.toggle('flat',l>0);canvas.classList.toggle('flat',l>0);
  if(!A.length&&l<3){labels.innerHTML='';say('No reports for this period','Pick other dates on the timeline below.','');return}
  if(l==0){globe=order.filter(i=>D.countries[i].n).slice(0,34);h=globe.map(i=>`<span class="pl" data-i="${i}">${esc(D.countries[i].name)}</span>`).join('')}
  if(l==1){const{rows,x0,x1,band,y0,hh,lx,top10}=axis;h=[1,100,1e4,1e6,1e8].filter(v=>Math.log10(v)<=top10).map(v=>`<i class="ln" style="left:${lx(v)}px;top:${y0}px;height:${hh*(rows.length+1)}px"></i><span class="ax" style="left:${lx(v)}px;top:${y0-24}px;transform:translateX(-50%)">${v<1e3?'$'+v:usd(v).replace('.0','')}</span>`).join('')+`<span class="ax" style="left:${x0+band/2}px;top:${y0-24}px;transform:translateX(-50%)">${small()?'≤100':'“100 or less”'}</span>`;
    const rest=A.reduce((s,c)=>s+c.u,0)-rows.reduce((s,i)=>s+D.countries[i].u,0);
    h+=[...rows.map(i=>[D.countries[i].name,D.countries[i].u,i]),...(A.length>rows.length?[[`${A.length-rows.length} others`,rest,-1]]:[])].map((r,k)=>`<span style="left:${small()?12:24}px;top:${y0+hh*(k+.5)-9}px;width:${x0-34}px;display:flex;justify-content:space-between;gap:6px"><b style="overflow:hidden;text-overflow:ellipsis">${esc(r[0])}</b>${small()?'':`<span class="ax">${usd(r[1])}</span>`}</span>`).join('')}
  if(l==2){const c=[0,0,0,0],u=[0,0,0,0];for(let i=0;i<N;i++)if(Pt.g[i]<4&&(sel<0||Pt.c[i]==sel)){c[Pt.g[i]]++;u[Pt.g[i]]+=Pt.u[i]}
    if(per.snaps.length)h=groups.map((g,k)=>`<span class="g" style="left:${Math.max(72,Math.min(W-72,g.x))}px;top:${g.y-g.r-62}px"><b>${usd(u[k])}</b>${k==3&&small()?'Basics only':METHOD[k]}<br><span class="ax">${num(c[k])} advertisers</span></span>`).join('')}
  if(l==3){const g=grid,f=D.days[g.off],e=D.days[D.days.length-1];for(let w=0;w<3;w++){const x=g.x0+w*(g.pw+g.gap);h+=`<b style="left:${x}px;top:${g.y0-40}px">${WN[w]}</b><span class="ax" style="left:${x}px;top:${g.y0-21}px">${dm(f)}</span><span class="ax" style="left:${x+g.pw}px;top:${g.y0-21}px;transform:translateX(-100%)">${dm(e)}</span>`}
    if(!small()){const X=g.x0+3*g.pw+2*g.gap+12;h+=`<span style="left:${X}px;top:${g.yy(g.act/2)-18}px"><b>${g.act} countries</b><br><span class="ax">collected daily</span></span>`;if(g.eu)h+=`<span style="left:${X}px;top:${g.yy(g.act+g.eu/2)-17}px"><b>${g.eu} countries</b><br><span class="ax">paused</span></span>`}}
  labels.innerHTML=h;labels.style.opacity=T<.72&&!calm.matches?0:1;
  const share=k=>{let n=0,u=0,a=0,b=0;for(let i=0;i<N;i++){a++;b+=Pt.u[i];if(k(i)){n++;u+=Pt.u[i]}}return[n/a,b?u/b:0]};
  if(l==0){const t=D.countries[order[0]];say(`${Math.round(t.u/wd.u*100)} of every 100 dollars went to ads in ${inName(t)}`,`Political and issue ads on Meta, ${per.label}, in ${wd.active} countries. Each dot is an advertiser. Bigger dots spent more.`,`Dots sit in the right country but at random spots inside it. ${euNote()}`)}
  if(l==1){const s=share(i=>Pt.kind[i]==1)[0];say(`${Math.round(s*100)}% of advertisers spent too little for Meta to say how much`,`Their reports only read “100 or less” in local currency, so they sit in the left-hand column. Everyone else is placed by dollars spent, ${per.label}.`,'Each step to the right is a hundred times more spending. Venezuela is left out: its old currency has no reliable exchange rate.')}
  if(l==2){if(!per.snaps.length)say('No targeting files for this period','The archive has spending for these dates, but no targeting files close to them. Try later dates.','');else{const[a,b]=share(i=>Pt.g[i]==0),none=share(i=>Pt.g[i]==4)[1];say(`${Math.round(a*100)}% of advertisers use lookalike audiences. They account for ${Math.round(b*100)}% of spending`,`Each advertiser appears once, under the most data-driven method it used. Totals count everything it spent ${per.label}, not only the ads using that method.`,`Methods come from ${per.snaps.length>1?`${per.snaps.length} sets of 30-day targeting files, the latest from`:'the 30-day targeting files of'} ${dmy2(per.snaps[0])}. Advertisers without a targeting record are left out: ${pc(none)} of spending.`)}}
  if(l==3){const s=D.status,m=D.days.slice(grid.off).filter(d=>D.empty.includes(d)),n=s.act.length-s.behind.length;say(`${n==s.act.length?`All ${n}`:`${n} of ${s.act.length}`} countries are up to date`,`Here every dot is one daily targeting file, ${dmy2(D.days[grid.off])} to ${dmy2(D.days[D.days.length-1])}. Gaps are days without data.`,m.length?`Missing worldwide in all three: ${listDays(m)}.`:'No day in this period is missing everywhere.')}
}
const say=(h,s,n)=>{$('#head').textContent=h;$('#sub').textContent=s;$('#note').textContent=n};
function placeLabels(M){
  const done=[],full=stage.classList.contains('near')?[]:texts,hits=(b,l)=>l.some(q=>b[0]<q[2]&&b[2]>q[0]&&b[1]<q[3]&&b[3]>q[1]);for(const e of labels.children){const i=+e.dataset.i,c=D.countries[i],v=unit(c.lon,c.lat),x=cx+(M[0]*v[0]+M[1]*v[1]+M[2]*v[2])*R*view.z,y=cy-(M[3]*v[0]+M[4]*v[1]+M[5]*v[2])*R*view.z,z=M[6]*v[0]+M[7]*v[1]+M[8]*v[2],w=e._w??=e.offsetWidth;
    const on=i==sel,b=[x-w/2-4,y-10,x+w/2+4,y+10],ok=z>.3&&(on||done.length<9*view.z&&!hits(b,done)&&!hits(b,full))&&x>0&&x<W&&y>0&&y<H;
    if(ok)done.push(b);e.style.opacity=ok?1:0;e.classList.toggle('on',on);e.style.transform=`translate(${x-w/2}px,${y-9}px)`}
}

/* ---------- Frame loop ---------- */
let last=0,grow=1;
function frame(t){
  requestAnimationFrame(frame);const real=Math.min(1,(t-last)/1e3||.016),dt=Math.min(.05,real);last=t;if(document.hidden||!gl)return;
  const still=calm.matches;
  if(view.to){const k=still?1:1-Math.exp(-dt*4.6);let d=((view.to[0]-view.lon+540)%360)-180;view.lon+=d*k;view.lat+=(view.to[1]-view.lat)*k;if(Math.abs(d)<.05&&Math.abs(view.to[1]-view.lat)<.05)view.to=null;dirty=true}
  else if(!dragging&&(Math.abs(view.vx)>.4||Math.abs(view.vy)>.4)){view.lon+=view.vx*dt;view.lat=Math.max(-80,Math.min(80,view.lat+view.vy*dt));const f=Math.exp(-dt*3.4);view.vx*=f;view.vy*=f;dirty=true}
  else if(view.idle&&!still&&lens==0&&T>=1&&!hover){view.lon+=dt*2.2;dirty=true}
  if(Math.abs(view.tz-view.z)>.002){view.z+=(view.tz-view.z)*(still?1:1-Math.exp(-dt*9));dirty=true}
  const g=sel>=0?1:0;if(Math.abs(selAmt-g)>.004){selAmt+=(g-selAmt)*(still?1:1-Math.exp(-dt*8));dirty=true}
  if(ready&&T<1){T=still?1:Math.min(1,T+real/(queued>=0?.5:from==4?2.6:1.7));dirty=true;if(T>=.72)labels.style.opacity=1;if(T>=1&&queued>=0){const q=queued;queued=-1;start(q)}}
  if(grow<1){grow=still?1:Math.min(1,grow+real/.7);dirty=true}
  if(!dirty)return;dirty=false;draw();
}
function draw(){
  const M=rot(),MT=[M[0],M[3],M[6],M[1],M[4],M[7],M[2],M[5],M[8]],r=R*view.z;
  gl.viewport(0,0,canvas.width,canvas.height);gl.clearColor(0,0,0,0);gl.clear(gl.COLOR_BUFFER_BIT);gl.enable(gl.BLEND);gl.blendFunc(gl.ONE,gl.ONE_MINUS_SRC_ALPHA);
  const e=T<.5?2*T*T:1-(2-2*T)**2/2,vis=lens==0?(from==4||from==0?1:e):from==0?1-e:0;
  if(lvao&&vis>.01){gl.useProgram(ink.p);const u=ink.u;gl.uniformMatrix3fv(u.uM,false,MT);gl.uniform2f(u.uC,cx,cy);gl.uniform2f(u.uRes,W,H);gl.uniform1f(u.uR,r);gl.uniform1f(u.uVis,vis*(sel>=0?1-.35*selAmt:1));gl.uniform3fv(u.uInk,pal.slice(0,3));gl.bindVertexArray(lvao);gl.drawArrays(gl.LINES,0,ln)}
  if(ready){gl.useProgram(dots.p);const u=dots.u;gl.uniformMatrix3fv(u.uM,false,MT);gl.uniform2f(u.uC,cx,cy);gl.uniform2f(u.uRes,W,H);gl.uniform1f(u.uR,r);gl.uniform1f(u.uZ,Math.sqrt(view.z)*Math.min(1,R/300+.15));gl.uniform1f(u.uT,T);gl.uniform1f(u.uG,1-(1-grow)**3);gl.uniform1f(u.uDpr,dpr);gl.uniform1f(u.uCell,grid.cell);gl.uniform1f(u.uSel,sel);gl.uniform1f(u.uSelAmt,selAmt);gl.uniform1f(u.uPin,lens==3?-1:pin);gl.uniform1i(u.uFrom,from);gl.uniform1i(u.uTo,lens);gl.uniform3fv(u['uPal[0]'],pal);gl.bindVertexArray(vao);gl.drawArrays(gl.POINTS,0,NP)}
  stage.classList.toggle('near',lens==0&&(sel>=0||view.tz>1.2));if(lens==0&&D)placeLabels(M);
}
function start(l){if(l==lens&&T>0)return;if(T<1&&ready){if(l==from&&queued<0){from=lens;lens=l;T=1-T}else{queued=l;return}}else{from=lens;lens=l;T=0}
  if(l==0&&sel>=0){const i=pin,c=D.countries[sel];view.to=i>=0?[Pt.x[i],Pt.y[i]]:[c.lon,Math.max(-60,Math.min(65,c.lat))];view.tz=Math.max(view.tz,2)}
  hideTip();if(ready){annotate();layout()}panel();dirty=true}
function go(name,push=true){const l=LENS.indexOf(name);if(l<0)return;document.querySelectorAll('nav button').forEach(b=>b.setAttribute('aria-current',b.dataset.lens==name));if(push&&location.hash!='#'+name)history.replaceState(null,'',location.search+'#'+name);canvas.setAttribute('aria-label',['Globe of advertisers. Drag or use the arrow keys to turn it.','Advertisers by country and amount spent','Advertisers grouped by targeting method','Daily targeting files by country and date'][l]);start(l)}

/* ---------- Pointer ---------- */
let dragging=false,hover=false,moved=0,px=0,py=0,pt=0;
canvas.addEventListener('pointerdown',e=>{if(lens)return;dragging=true;moved=0;px=e.clientX;py=e.clientY;pt=e.timeStamp;view.vx=view.vy=0;view.to=null;view.idle=false;canvas.setPointerCapture(e.pointerId);canvas.classList.add('drag');hideTip()});
canvas.addEventListener('pointermove',e=>{if(dragging){const dx=e.clientX-px,dy=e.clientY-py,k=57.3/(R*view.z),dt=Math.max(.008,(e.timeStamp-pt)/1e3);moved+=Math.abs(dx)+Math.abs(dy);view.lon-=dx*k;view.lat=Math.max(-80,Math.min(80,view.lat+dy*k));view.vx=view.vx*.6-dx*k/dt*.4;view.vy=view.vy*.6+dy*k/dt*.4;px=e.clientX;py=e.clientY;pt=e.timeStamp;dirty=true}else if(e.pointerType!='touch')probeAt(e)});
const up=e=>{canvas.classList.remove('drag');const was=dragging;dragging=false;if(e.type=='pointercancel')return;if(!was||moved<6){if(was)view.vx=view.vy=0;const p=pick(e);if(p){if(p.file)choose(p.file[3]);else{choose(Pt.c[p.i],false);showTip(p,e)}}else if(sel>=0)choose(-1)}};
canvas.addEventListener('pointerup',up);canvas.addEventListener('pointercancel',up);
canvas.addEventListener('pointerleave',()=>{hover=false;hideTip()});
let raf=0;const probeAt=e=>{hover=true;if(raf)return;raf=requestAnimationFrame(()=>{raf=0;const p=pick(e);if(p)showTip(p,e);else hideTip()})};
canvas.addEventListener('wheel',e=>{if(lens||!(innerWidth>=900||e.ctrlKey))return;e.preventDefault();view.idle=false;view.tz=Math.max(1,Math.min(9,view.tz*Math.exp(-e.deltaY*.0022)));dirty=true},{passive:false});
$('#zin').onclick=()=>{view.idle=false;view.tz=Math.min(9,view.tz*1.6)};$('#zout').onclick=()=>view.tz=Math.max(1,view.tz/1.6);
canvas.addEventListener('keydown',e=>{const k={ArrowLeft:[-12,0],ArrowRight:[12,0],ArrowUp:[0,10],ArrowDown:[0,-10]}[e.key];if(k&&!lens){e.preventDefault();view.idle=false;view.to=[view.lon+k[0],Math.max(-80,Math.min(80,view.lat+k[1]))]}else if(e.key=='Escape')choose(-1)});
function pick(e){
  if(!ready||T<1)return null;const b=canvas.getBoundingClientRect(),x=e.clientX-b.left,y=e.clientY-b.top;let best=null,bd=lens==3?6:12;
  if(lens==3){const g=grid;for(const q of cells){const X=g.x0+q[0]*(g.pw+g.gap)+(q[2]-g.off+.5)*g.dx;if(Math.abs(X-x)>6)continue;const d=Math.hypot(X-x,g.yy(q[1])-y);if(d<bd){bd=d;best={file:q,x:X,y:g.yy(q[1])}}}return best}
  const M=rot(),r=R*view.z,z=Math.sqrt(view.z);
  for(let i=0;i<N;i++){let X,Y,s;if(lens==0){const a=uv[i*3],c=uv[i*3+1],d=uv[i*3+2];if(M[6]*a+M[7]*c+M[8]*d<.08)continue;X=cx+(M[0]*a+M[1]*c)*r;Y=cy-(M[3]*a+M[4]*c+M[5]*d)*r;s=size[i]*z}else if(lens==1){X=rank[i*2];Y=rank[i*2+1];s=size[i];if(X<0||Pt.kind[i]==2)continue}else{X=grp[i*3];Y=grp[i*3+1];s=grp[i*3+2];if(!s)continue}
    if(sel>=0&&Pt.c[i]!=sel&&lens)continue;const dx=X-x,dy=Y-y;if(dx>30||dx<-30||dy>30||dy<-30)continue;const d=Math.max(0,Math.hypot(dx,dy)-s/2)+s*.01;if(d<bd){bd=d;best={i,x:X,y:Y}}}
  return best;
}
let tipFor=-1;const amount=i=>Pt.kind[i]==1?'100 or less in local currency':Pt.kind[i]==2?'amount not convertible':usd(Pt.u[i]);
function showTip(p,e){
  if(p.file){const q=p.file;tip.innerHTML=`<b>${esc(D.countries[q[3]].name)}</b>${WN[q[0]].replace('files','file')} for ${dmy2(D.days[q[2]])}`}
  else{const i=p.i,c=D.countries[Pt.c[i]],id=Pt.id[i],nm=nameOf(id);tipFor=id;if(nm===undefined)loadNames([id]).then(()=>{if(!tip.hidden&&tipFor==id)showTip(p,e)}).catch(()=>{});
    tip.innerHTML=`<b>${esc(nm===undefined?'Loading name':nm||'Unnamed page')}</b>${esc(c.name)}, ${amount(i)}<br>${per.tiles.length>1?'At least ':''}${num(Pt.a[i])} ad${Pt.a[i]==1?'':'s'}${Pt.g[i]<4?'<br>'+METHOD[Pt.g[i]]:''}`}
  tip.hidden=false;const w=tip.offsetWidth,h=tip.offsetHeight,x=Math.max(8,Math.min(W-w-8,p.x+14)),y=p.y-h-12<8?p.y+16:p.y-h-12;tip.style.transform=`translate(${x}px,${y}px)`}
const hideTip=()=>tip.hidden=true;
function choose(i,fly=true){pin=-1;sel=i;if(i>=0){view.idle=false;if(fly&&lens==0){const c=D.countries[i];view.to=[c.lon,Math.max(-60,Math.min(65,c.lat))];if(view.tz<2)view.tz=2}}else view.tz=1;
  if(lens==2)annotate();if(i>=0&&lens==0&&!globe.includes(i)){annotate();labels.insertAdjacentHTML('afterbegin',`<span class="pl" data-i="${i}">${esc(D.countries[i].name)}</span>`)}panel();Ribbon.draw();dirty=true}

/* ---------- Side panel ---------- */
const bar=(l,v,w,c)=>`<div class="bar"><span title="${esc(l)}">${esc(l)}</span><span>${v}</span><i style="--w:${Math.max(.5,w*100)}%${c?`;--c:var(--${c})`:''}"></i></div>`;
const aim=o=>o.m?`<h4>How the money is aimed</h4>${[['Lookalike audiences',o.m[0],'la'],['Custom audiences',o.m[1],'cu'],['Uploaded customer lists',o.m[2],'cu'],['Interests and behaviours',o.m[3],'it']].map(r=>bar(r[0],pc(r[1]),r[1],r[2])).join('')}<p class="s">Share of spend on ads that used each method. One ad can use several.</p>`:'';
const ages=o=>o.age?`<h4>Ages the ads could reach</h4><div class="ages" role="img" aria-label="Share of spend open to each age: ${pc(o.age[5])} at 18, ${pc(o.age[22])} at 35, ${pc(o.age[52])} at 65 and over">${o.age.map((v,i)=>`<i style="--h:${v*100}%" title="Age ${i==52?'65 and over':13+i}: ${pc(v)} of spend"></i>`).join('')}</div><div class="agex"><span>13</span><span>26</span><span>39</span><span>52</span><span>65+</span></div>`:'';
const ints=o=>o.int?.[0]?.[1]>0?`<h4>Interests with the most money behind them</h4>${o.int.filter(r=>r[1]>0).map(r=>bar(r[0],usd(r[1]),r[1]/o.int[0][1],'it')).join('')}`:'';
function filesOf(i){const f=D.files[i];return f?`<h4>Targeting files, ${dm(D.days[0])} to ${dm(D.days[D.days.length-1])}</h4>${WIN.map((w,k)=>f[w]?`<div class="s">${WN[k]}, ${num(f[w].n)} archived in all</div><div class="strip" role="img" aria-label="${WN[k]}: ${[...f[w].b].filter(c=>c=='1').length} of ${D.days.length} days present">${[...f[w].b].map((c,d)=>`<i class="${c=='1'?'':'o'}" title="${dm(D.days[d])}: ${c=='1'?'archived':'no file'}"></i>`).join('')}</div>`:'').join('')}`:''}
const how=()=>{const t=per.tiles.length;return`${t>1?`Added up from ${t} reports, because Meta only publishes fixed periods. Amounts of “100 or less” in any one report count as zero, so totals usually run a few percent low.`:'Amounts Meta reports as “100 or less” count as zero.'}${per.gaps.length?` No report covers ${listDays(per.gaps)}.`:''}`};
const top=(l)=>{const id=l.map(i=>Pt.id[i]);if(id.some(x=>nameOf(x)===undefined))loadNames(id).then(()=>panel(true)).catch(()=>{});return l.map(i=>bar(nameOf(Pt.id[i])??'Loading name',usd(Pt.u[i]),Pt.u[i]/Pt.u[l[0]])).join('')};
function panel(keep){
  if(!D)return;const at=side.scrollTop;draw2();requestAnimationFrame(()=>side.scrollTop=keep===true?at:0)}
function draw2(){
  if(sel>=0){const c=D.countries[sel],eu=EU.has(c.cc)&&per.to>=EU_STOP,unk=c.nofx&&!c.u;
    side.innerHTML=`<button class="back" id="back">All countries</button><h3>${esc(c.name)}</h3>${c.n?`<div class="fig">${!c.u?'Unknown':usd(c.u)}</div><p class="s">${unk?'Reported in old bolívars, which have no reliable exchange rate.':!c.u?'Every advertiser here spent “100 or less” in local currency, so Meta gives no exact amounts.':`At least, ${per.label}.`} ${num(c.n)} advertisers, ${per.tiles.length>1?'at least ':''}${num(c.ads)} ads.</p>`:`<p class="s">No ad reports for this place ${per.label}.</p>`}
    ${eu?`<p class="warn">Meta stopped political ads in the EU in October 2025, so there are no reports after that.${!c.n&&META.first<='2025-09-04'?'<button class="back" id="eu">Show the last 30 days before the stop</button>':''}</p>`:''}
    ${c.n&&c.miss&&!eu?`<p class="warn">Reports for this country are missing for ${c.miss} of these ${per.n} days, so its real spending was higher.</p>`:''}
    ${c.top.length?`<h4>Biggest spenders</h4>${top(c.top)}`:''}${aim(c)}${ages(c)}${ints(c)}${filesOf(sel)}`;
    $('#back').onclick=()=>choose(-1);if($('#eu'))$('#eu').onclick=()=>setPeriod('2025-09-04','2025-10-03');return}
  if(lens==3){const s=D.status,nm=l=>{const n=l.map(i=>D.countries[i].name);return n.length>8?n.slice(0,8).join(', ')+` and ${n.length-8} more`:n.join(', ')},bad=HEALTH.runs.filter(w=>w.runs&&w.runs.end.slice(0,5).some(x=>x=='failure'));
    side.innerHTML=`<h3>Pipeline health</h3><p class="s">Checked ${dmy(HEALTH.checked.slice(0,10))}.</p>
    <div class="fig">${num(HEALTH.archive.targeting)}</div><p class="s">daily targeting files archived, plus ${num(HEALTH.archive.reports)} spending reports.</p>
    <h4>What stands out</h4><ul class="find">
    ${s.behind.length?`<li><b class="bad">${s.behind.length} countries are behind</b><p>${esc(nm(s.behind))}. At least one of their targeting files is older than the newest report.</p></li>`:'<li><b>Every country is up to date</b><p>All targeting files match the newest report.</p></li>'}
    ${bad.length?`<li><b class="bad">Recent runs failed</b><p>${esc(bad.map(w=>w.label).join(', '))}. See the list below.</p></li>`:''}
    <li><b>${D.empty.length?`${D.empty.length} day${D.empty.length>1?'s are':' is'} missing worldwide`:'No day is missing worldwide'}</b><p>${D.empty.length?`In this period: ${listDays(D.empty,8)}.`:'Every day of this period has targeting files from at least one country.'}</p></li>
    <li><b>Targeting spend is not country spend</b><p>Totals in the targeting files are each page’s spending worldwide. This page takes spend from the reports instead.</p></li></ul>
    <h4>Last five runs of each job</h4><div class="wf">${HEALTH.runs.filter(w=>w.runs).map(w=>`<span>${esc(w.label)}</span><div>${w.runs.end.slice(0,5).map((e,k)=>[e,w.runs.at[k]]).reverse().map(([e,a])=>`<i class="${esc(e)}" role="img" aria-label="${esc(e.replace('_',' '))}" title="${esc(e.replace('_',' '))}, started ${dm(a.slice(0,10))}">${{success:'✓',failure:'✕',cancelled:'–',in_progress:'…'}[e]||'?'}</i>`).join('')}</div>`).join('')}</div><p class="s">✓ finished, ✕ failed, – stopped early, … running. Newest on the right.</p>`;return}
  const w=D.world,A=act().sort((a,b)=>b.u-a.u);
  const list=`<h4>All countries</h4><table><thead><tr><th>Country</th><th>Spend</th><th>Advertisers</th></tr></thead><tbody>${A.map(c=>`<tr><td><button data-cc="${c.cc}">${esc(c.name)}</button></td><td>${c.nofx&&!c.u?'n/a':usd(c.u)}</td><td>${num(c.n)}</td></tr>`).join('')}</tbody></table>`;
  side.innerHTML=`<h3>${w.active} countries</h3><div class="fig">${usd(w.u)}</div><p class="s">At least, ${per.label}. ${num(w.n)} advertisers ran ${per.tiles.length>1?'at least ':''}${num(w.ads)} ads.</p>${lens==2?aim(w)+ages(w)+ints(w)+list:list+aim(w)+ages(w)+ints(w)}<p class="s" style="margin-top:26px">${how()} Converted to dollars at the exchange rates of the time. Built from <a href="https://github.com/favstats/meta_ad_reports2">meta_ad_reports2</a> and <a href="https://github.com/favstats/meta_ad_targeting">meta_ad_targeting</a>. Not affiliated with Meta.</p>`;
}
side.addEventListener('click',e=>{const b=e.target.closest('[data-cc]');if(b)choose(D.countries.findIndex(c=>c.cc==b.dataset.cc))});

/* ---------- Search ---------- */
const q=$('#q'),hits=$('#hits');if(innerWidth<900)q.placeholder='Search';let res=[],cur=0;
const drawHits=()=>{hits.hidden=!res.length;q.setAttribute('aria-expanded',!hits.hidden);hits.innerHTML=res.map((r,k)=>`<li role="option" id="h${k}" aria-selected="${k==cur}" data-k="${k}"><span>${esc(r.t)}</span><span>${esc(r.s)}</span></li>`).join('');if(res.length)q.setAttribute('aria-activedescendant','h'+cur);else q.removeAttribute('aria-activedescendant')};
q.addEventListener('focus',()=>everyName());
q.addEventListener('input',()=>{const s=q.value.trim().toLowerCase();res=[];cur=0;if(s&&D){D.countries.forEach((c,i)=>{if(c.name.toLowerCase().includes(s)||c.cc.toLowerCase()==s)res.push({t:c.name,s:c.n?usd(c.u):'no reports in this period',c:i,k:c.name.toLowerCase().startsWith(s)?0:1})});res.sort((a,b)=>a.k-b.k);res=res.slice(0,4);
  if(s.length>1){for(let i=0;i<N&&res.length<9;i++){const t=nameOf(Pt.id[i]);if(t&&t.toLowerCase().includes(s))res.push({t,s:`${D.countries[Pt.c[i]].name}, ${Pt.kind[i]==1?'≤100':Pt.kind[i]==2?'n/a':usd(Pt.u[i])}`,p:i})}if(!allNames&&res.length<9)res.push({t:'Loading more advertiser names',s:''})}
  if(!res.length)res=[{t:'Nothing matches. Try a shorter word.',s:''}]}drawHits()});
const take=r=>{if(!r||(r.c===undefined&&r.p===undefined))return;res=[];drawHits();q.value='';q.blur();if(r.p!==undefined){if(lens==3)go('spend');choose(Pt.c[r.p],false);pin=r.p;if(lens==0){view.to=[Pt.x[r.p],Pt.y[r.p]];view.tz=Math.max(view.tz,2.6)}const i=r.p;setTimeout(()=>{if(pin!=i)return;const M=rot(),v=[uv[i*3],uv[i*3+1],uv[i*3+2]],k=R*view.z,p=lens==0?[cx+(M[0]*v[0]+M[1]*v[1])*k,cy-(M[3]*v[0]+M[4]*v[1]+M[5]*v[2])*k]:lens==1?[rank[i*2],rank[i*2+1]]:[grp[i*3],grp[i*3+1]];if(p[0]>0)showTip({i,x:p[0],y:p[1]})},calm.matches?60:1500)}else choose(r.c)};
q.addEventListener('keydown',e=>{if(e.key=='ArrowDown'||e.key=='ArrowUp'){e.preventDefault();cur=(cur+(e.key=='ArrowDown'?1:-1)+res.length)%Math.max(1,res.length);drawHits()}else if(e.key=='Enter')take(res[cur]);else if(e.key=='Escape'){res=[];drawHits()}});
hits.addEventListener('pointerdown',e=>{const l=e.target.closest('li');if(l){e.preventDefault();take(res[+l.dataset.k])}});q.addEventListener('blur',()=>setTimeout(()=>{hits.hidden=true},120));

/* ---------- Start ---------- */
document.querySelectorAll('nav button').forEach(b=>b.onclick=()=>go(b.dataset.lens));
addEventListener('hashchange',()=>go(location.hash.slice(1)||'spend',false));
new MutationObserver(paint).observe(root,{attributes:true,attributeFilter:['data-theme']});matchMedia('(prefers-color-scheme:dark)').addEventListener('change',paint);
async function load(f){const r=await fetch(f);if(!r.ok)throw Error(`${f} answered ${r.status}`);if(!f.endsWith('.gz'))return r.json();
  const b=await r.arrayBuffer(),h=new Uint8Array(b,0,2);   // some servers unpack .gz files on the way
  return JSON.parse(h[0]==31&&h[1]==139?await new Response(new Blob([b]).stream().pipeThrough(new DecompressionStream('gzip'))).text():new TextDecoder().decode(b))}
const kept=new Map(),get=f=>{if(!kept.has(f))kept.set(f,load(f).catch(e=>{kept.delete(f);throw e}));return kept.get(f)};
const names=new Map();let allNames=false;const nameOf=id=>names.get(Math.floor(id/META.block))?.[id%META.block];
const loadNames=ids=>Promise.all([...new Set(ids.map(i=>Math.floor(i/META.block)))].map(async b=>{if(!names.has(b))names.set(b,await get(`data/n/${b}.json.gz`))}));
const everyName=()=>{if(!Pt||allNames)return;const for_=Pt;loadNames(Pt.id).then(()=>{if(Pt==for_)allNames=true;if(document.activeElement==q&&q.value)q.dispatchEvent(new Event('input'))}).catch(()=>{})};

/* ---------- Period ---------- */
const mix=(i,k)=>{let h=Math.imul(i+1,0x9E3779B1)^Math.imul(k+7,0x85EBCA6B);h^=h>>>15;h=Math.imul(h,0x2C1B3C6D);h^=h>>>12;return(h>>>0)/4294967296};   // same advertiser, same spot
const words=(from,to)=>{const n=between(from,to)+1;return from==to?`on ${dmy(to)}`:n==between(from,META.last)+1&&[7,30,90,365].includes(n)?`in the ${n==365?'year':n+' days'} to ${dmy(to)}`:`from ${from.slice(0,4)==to.slice(0,4)?dm(from):dmy2(from)} to ${dmy2(to)}`};
let turn=0;
async function setPeriod(from,to,push=true){
  if(from>to)[from,to]=[to,from];from=from<META.first?META.first:from;to=to>META.last?META.last:to<META.first?META.first:to;if(from>to)from=to;
  const me=++turn,c=cover(META.reports,from,to),snaps=snapshots(META.targeting,from,to);Ribbon.set(from,to);Ribbon.busy(0,1);
  let done=0;const all=c.tiles.length+snaps.length,tick=x=>{if(me==turn)Ribbon.busy(++done,all);return x};
  try{
    const[rep,tar]=await Promise.all([Promise.all(c.tiles.map(t=>get(`data/r/${t.days}/${t.end}.json.gz`).then(tick))),Promise.all(snaps.map(d=>get(`data/t/${d}.json.gz`).then(tick)))]);
    if(me!=turn)return;
    per={from,to,n:between(from,to)+1,tiles:c.tiles,gaps:c.gaps,snaps,label:words(from,to)};build(rep,tar);Ribbon.busy(1,1);Ribbon.done();
    if(push){const last=to==META.last,n=per.n;history.replaceState(null,'',(last&&n==30?location.pathname:last&&[7,90,365].includes(n)?`?days=${n}`:`?from=${from}&to=${to}`)+location.hash)}
  }catch(e){if(me!=turn)return;console.error(e);Ribbon.busy(1,1);if(per){Ribbon.set(per.from,per.to);Ribbon.say(`Could not load that period: ${e.message}. Try again.`)}else throw e}
}
function build(rep,tar){
  const old=new Map();if(Pt)for(let i=0;i<N;i++)old.set(Pt.id[i],size[i]);const pinned=pin>=0?Pt.id[pin]:-1;
  Pt=combine(rep,META.pages,PLACES.map(p=>p.cc));N=Pt.id.length;allNames=false;hideTip();
  // method per advertiser: the newest targeting file that has it
  const g=new Int8Array(META.pages).fill(4);for(const f of tar)for(const k in f)for(let j=0,p=0;f[k].i&&j<f[k].i.length;j++){p+=f[k].i[j];if(g[p]==4)g[p]=+f[k].g[j]}
  Pt.g=Pt.id.map(i=>g[i]);
  const C=PLACES.map(p=>({cc:p.cc,name:p.name,lon:p.lon,lat:p.lat,u:0,n:0,ads:0,top:[],miss:0,nofx:false}));
  for(let i=0;i<N;i++){const c=C[Pt.c[i]];c.u+=Pt.u[i];c.n++;c.ads+=Pt.a[i];if(Pt.kind[i]==2)c.nofx=true;if(c.top.length<6&&Pt.u[i]>0)c.top.push(i)}
  for(const t of per.tiles)for(const cc of t.missing?t.missing.split(' '):[]){const c=C.find(x=>x.cc==cc);if(c)c.miss+=+t.days}
  const sum=(o,list,world)=>{let u=0;const m=[0,0,0,0],age=new Array(53).fill(0),int=new Map();for(const f of list){if(!f?.u)continue;u+=f.u;f.m.forEach((v,j)=>m[j]+=v);f.age.forEach((v,j)=>age[j]+=v);if(!world)f.int?.n.forEach((n,j)=>int.set(n,(int.get(n)||0)+f.int.s[j]))}
    for(const f of world||[])f?.int.n.forEach((n,j)=>int.set(n,(int.get(n)||0)+f.int.s[j]));
    if(u){o.m=m.map(v=>v/u);o.age=age.map(v=>Math.min(1,v/u));o.int=[...int].sort((a,b)=>b[1]-a[1]).slice(0,6)}return o};
  for(const c of C)sum(c,tar.map(f=>f[c.cc]));const A=C.filter(c=>c.n);
  D={countries:C,world:sum({u:A.reduce((s,c)=>s+c.u,0),n:N,ads:A.reduce((s,c)=>s+c.ads,0),active:A.length},tar.flatMap(f=>Object.values(f)),tar.map(f=>f.ZZ))};
  order=C.map((c,i)=>i).sort((a,b)=>C[b].u-C[a].u||C[b].n-C[a].n);
  // daily files: at least 30 days, up to the day after the period because files are named a day later
  const lastFile=HEALTH.last,end=addDays(per.to,1)<lastFile?addDays(per.to,1):lastFile,len=Math.max(30,Math.min(per.n,400));D.days=Array.from({length:len},(_,i)=>addDays(end,i-len+1));
  D.files=C.map(c=>{const f=HEALTH.files[c.cc];if(!f)return null;const o={};for(const w of WIN){const x=f[w];if(!x)continue;const b=new Array(len).fill('0');for(const[a,z]of x.r||[]){if(z<D.days[0]||a>end)continue;for(let k=Math.max(0,between(D.days[0],a));k<=Math.min(len-1,between(D.days[0],z));k++)b[k]='1'}o[w]={b:b.join(''),st:x.st,n:x.n}}return o});
  const st=i=>WIN.map(w=>HEALTH.files[C[i].cc]?.[w]?.st);D.status={act:order.filter(i=>st(i).some(x=>x=='fresh'||x=='behind_source')),late:order.filter(i=>!st(i).some(x=>x=='fresh'||x=='behind_source')&&st(i).some(x=>x&&x!='skipped_no_source')),off:[]};
  D.status.behind=D.status.act.filter(i=>st(i).some(x=>x!='fresh'));
  D.empty=D.days.filter((d,k)=>!D.files.some(f=>f&&WIN.some(w=>f[w]?.b[k]=='1')));
  // points: advertisers, plus spare ones when there are more files to show than advertisers
  NP=Math.max(N,D.files.reduce((s,f)=>s+(f?WIN.reduce((q,w)=>q+(f[w]?f[w].b.split('1').length-1:0),0):0),0));
  uv=new Float32Array(NP*3);size=new Float32Array(NP);seed=new Float64Array(NP);Pt.x=new Float32Array(N);Pt.y=new Float32Array(N);const m=new Float32Array(NP*4),was=new Float32Array(NP);
  for(let i=0;i<NP;i++){if(i>=N){seed[i]=mix(i,9);m[i*4+1]=-1;m[i*4+3]=-9;continue}
    const id=Pt.id[i],p=PLACES[Pt.c[i]].p,k=Math.floor(mix(id,1)*p.length/2);seed[i]=mix(id,2);
    const x=Pt.x[i]=p[k*2]/100+(mix(id,3)-.5)*.24,y=Pt.y[i]=p[k*2+1]/100+(mix(id,4)-.5)*.24;uv.set(unit(x,y),i*3);
    size[i]=1.3+Math.min(52,23*weight(Pt.u[i]));was[i]=old.get(id)??0;m.set([size[i],Pt.g[i],0,Pt.c[i]],i*4)}
  shuffle=Array.from({length:NP},(_,i)=>i).sort((a,b)=>seed[a]-seed[b]);
  if(pinned>=0){pin=Pt.id.indexOf(pinned)}
  if(!gl){layout();say(`${usd(D.world.u)} ${per.label}`,'This browser cannot draw the globe, so here is a flat map. The panel has every figure.','');flatMap();panel();return}
  attr('uv',0,3,uv);attr('meta',4,4,m);attr('seed',5,1,new Float32Array(seed));attr('was',6,1,was);grow=old.size?0:1;
  const first=!ready;if(first){from=4;T=0}layout();ready=true;annotate();layout();panel();if(sel>=0&&lens==0)choose(sel,false);dirty=true;
}
function flatMap(){ // no WebGL2: a plain dot map, everything else on the page still works
  const c=canvas.getContext('2d');if(!c)return;const k=Math.min(W/360,(H-200)/180);c.fillStyle=getComputedStyle(root).getPropertyValue('--ink');c.setTransform(dpr,0,0,dpr,0,0);c.fillStyle=getComputedStyle(document.body).color;c.clearRect(0,0,W,H);c.globalAlpha=.6;for(let i=0;i<N;i++){const s=size[i];c.fillRect(W/2+Pt.x[i]*k,H/2+50-Pt.y[i]*k,s,s)}}
(async()=>{
  try{
    if(gl){dots=prog(VS,FS);ink=prog(LV,LF);vao=gl.createVertexArray();paint();layout();load('land.json').then(l=>{engrave(l);draw()});requestAnimationFrame(frame)}
    const want=LENS.includes(location.hash.slice(1))?location.hash.slice(1):'spend';
    [META,HEALTH,PLACES]=await Promise.all([load('data/meta.json'),load('data/health.json.gz'),load('places.json')]);
    META.reports=META.reports.filter(r=>r.end);META.last=META.reports.filter(r=>r.days=='30').map(r=>r.end).sort().pop();
    META.first=META.reports.map(r=>addDays(r.end,1-r.days)).sort()[0];META.targeting??=[];
    HEALTH.last=Object.values(HEALTH.files).flatMap(f=>Object.values(f).map(x=>x.last||'')).sort().pop();
    lens=LENS.indexOf(want);document.querySelectorAll('nav button').forEach(b=>b.setAttribute('aria-current',b.dataset.lens==want));
    const years=[];for(let y=+META.first.slice(0,4);y<=+META.last.slice(0,4);y++)years.push(y);
    Ribbon.init({first:META.first,last:META.last,change:setPeriod,years:Promise.all(years.map(y=>get(`data/d/${y}.json.gz`).catch(()=>null))),country:()=>sel>=0?D.countries[sel]:null});
    const u=new URLSearchParams(location.search),ok=x=>/^\d{4}-\d\d-\d\d$/.test(x||'')&&!isNaN(Date.parse(x)),n=Math.max(1,Math.min(3650,+u.get('days')||30));
    await setPeriod(ok(u.get('from'))&&ok(u.get('to'))?u.get('from'):addDays(META.last,1-n),ok(u.get('from'))&&ok(u.get('to'))?u.get('to'):META.last,false);
    if(gl){let last=[W,H];new ResizeObserver(()=>{const b=stage.getBoundingClientRect();if(b.width!=last[0]||b.height!=last[1]){last=[b.width,b.height];layout()}}).observe(stage);
      document.fonts?.ready.then(()=>{for(const e of labels.children)e._w=undefined;layout()})}
  }catch(e){console.error(e);$('#head').textContent='The archive did not load';$('#sub').textContent=`${e.message}. Reload the page to try again.`}
})();
}
