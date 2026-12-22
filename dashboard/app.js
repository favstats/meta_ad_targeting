{
const {addDays,between,cover,combine,snapshots}=Period,{usd,num,pc,dm,dmy,dmy2}=Fmt,{Stories,METHOD,EU,EU_STOP,WN,WIN,Author}=Scenes;
const $=s=>document.querySelector(s),root=document.documentElement;
const esc=s=>String(s).replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
const calm=matchMedia('(prefers-reduced-motion:reduce)'),wide=matchMedia('(min-width:900px)');
const NAMES=Object.keys(Stories),TITLE={spend:'Spend',advertisers:'Advertisers',targeting:'Targeting',pipeline:'Pipeline',alltime:'All time',author:'Author'};
const KIND1=['Politician','Party or political group','Charity or cause','Government','News and media','Creator or public figure','Company or other page'];
const canvas=$('#gl'),stage=$('#stage'),labels=$('#labels'),tip=$('#tip'),side=$('#side'),steps=$('#steps'),tag=$('#tag');
const gl=canvas.getContext('webgl2',{antialias:true,alpha:true,premultipliedAlpha:true});
let D,Pt,N=0,NP=0,META,HEALTH,PLACES,PEOPLE,MONTHS=null,LIFE=null,ADS=null,REPOS=null,per=null,W=0,H=0,dpr=1,R=300,cx=0,cy=0,uv,size,seed,shuffle,order,at=new Map();
let story=0,scenes=[],cache=new Map(),tops=[],p=0,goal=0,flight=null,active=-1,sel=-1,selAmt=0,pin=-1,info=false,aimed=false,cloud=[],zips=[],ready=false,dirty=true,box=null,now=0;
const view={lon:-60,lat:22,z:1,vx:0,vy:0,to:null,tz:1,idle:true},still=()=>calm.matches||!gl;

/* ---------- WebGL: two scenes are on the card at a time, and every dot travels from one to the other ---------- */
const sh=(t,s)=>{const o=gl.createShader(t);gl.shaderSource(o,s);gl.compileShader(o);if(!gl.getShaderParameter(o,gl.COMPILE_STATUS))throw Error(gl.getShaderInfoLog(o));return o};
const prog=(v,f)=>{const p=gl.createProgram();gl.attachShader(p,sh(gl.VERTEX_SHADER,v));gl.attachShader(p,sh(gl.FRAGMENT_SHADER,f));gl.linkProgram(p);if(!gl.getProgramParameter(p,gl.LINK_STATUS))throw Error(gl.getProgramInfoLog(p));
  const u={},n=gl.getProgramParameter(p,gl.ACTIVE_UNIFORMS);for(let i=0;i<n;i++){const k=gl.getActiveUniform(p,i).name;u[k]=gl.getUniformLocation(p,k)}return{p,u}};
const VS=`#version 300 es
precision highp float;
layout(location=0) in vec3 aGlobe;            // place on the unit sphere
layout(location=1) in vec4 aA;                // x, y, size, alpha in the scene it leaves
layout(location=2) in vec2 hA;                // colour, country
layout(location=3) in vec4 aB;                // the same in the scene it goes to
layout(location=4) in vec2 hB;
layout(location=5) in float aSeed;
uniform mat3 uM; uniform vec2 uC,uRes,uG,uD; uniform float uR,uZ,uT,uDpr,uSel,uSelAmt,uPin,uTime; uniform vec3 uPal[6],uHand; uniform vec2 uPlay;
out vec4 vCol; out float vPx;
vec4 place(vec4 q,float globe){
  if(globe<.5)return q;
  vec3 v=uM*aGlobe;return vec4(uC+vec2(v.x,-v.y)*uR,q.z*uZ,q.w*smoothstep(0.,.16,v.z));
}
float keep(float c){return uSel<0.||abs(c-uSel)<.5?1.:mix(1.,.13,uSelAmt);}
void main(){
  vec4 a=place(aA,uG.x),b=place(aB,uG.y);
  if(aB.w==0.)b.xy=a.xy; if(aA.w==0.)a.xy=b.xy;
  float t=clamp((uT-aSeed*.45)/.55,0.,1.);t=t<.5?4.*t*t*t:1.-pow(-2.*t+2.,3.)/2.;
  vec2 d=b.xy-a.xy,q=mix(a.xy,b.xy,t)+vec2(-d.y,d.x)*sin(3.14159*t)*.2*(aSeed-.35);
  float s=mix(a.z,b.z,t),al=mix(a.w*keep(hA.y),b.w*keep(hB.y),t);
  // while nothing else happens the dots float a little, the small ones most
  q+=vec2(sin(uTime*.7+aSeed*57.),cos(uTime*.6+aSeed*91.))*mix(uD.x,uD.y,t)*1.5/(1.+s*.12);
  // in some scenes the dots make way for the pointer
  vec2 m=q-uHand.xy;float l=length(m);q+=m/max(l,1.)*uHand.z*mix(uPlay.x,uPlay.y,t)*(26.+44.*aSeed)*exp(-l*l/6400.);
  vec3 c=mix(uPal[int(hA.x+.5)],uPal[int(hB.x+.5)],t);
  if(float(gl_VertexID)==uPin&&al>.01){c=uPal[5];al=1.;s=max(s,10.);}
  if(al<.004){gl_Position=vec4(3.,3.,0.,1.);gl_PointSize=1.;return;}
  float px=max(s*uDpr,1.);
  gl_Position=vec4(q.x/uRes.x*2.-1.,1.-q.y/uRes.y*2.,0.,1.);gl_PointSize=px+1.;vPx=px;vCol=vec4(c,al);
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
let dots,ink,vao,lvao,ln=0,fixed={};
const unit=(lo,la)=>{lo*=Math.PI/180;la*=Math.PI/180;return[Math.cos(la)*Math.cos(lo),Math.cos(la)*Math.sin(lo),Math.sin(la)]};
const upload=(b,data)=>{gl.bindBuffer(gl.ARRAY_BUFFER,b);gl.bufferData(gl.ARRAY_BUFFER,data,gl.STATIC_DRAW);return b};
const point=(i,n,b)=>{gl.bindBuffer(gl.ARRAY_BUFFER,b);gl.enableVertexAttribArray(i);gl.vertexAttribPointer(i,n,gl.FLOAT,false,0,0)};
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

/* ---------- Scenes ---------- */
const small=()=>!wide.matches,ruler=document.createElement('canvas').getContext('2d');
const X={weight:u=>Math.sqrt(Math.max(0,u)/(5e4*per.n)),   // dot size shows spend per day, so periods of any length compare
  tw:(t,bold)=>{ruler.font=`${bold?600:400} ${small()?12:13}px "Schibsted Grotesk",system-ui,sans-serif`;return ruler.measureText(t).width},
  nm:i=>{const n=nameOf(Pt.id[i]);if(n===undefined)wantName(Pt.id[i]);return n===undefined?'…':n.replace(/\s+/g,' ').trim()||'an unnamed page'},listDays:l=>listDays(l),glyphs:(...a)=>glyphs(...a)};
function facts(){const all=X.N==N?X.all:X.all=Array.from({length:N},(_,i)=>i);
  Object.assign(X,{Pt,N,D,per,sel,size,seed,shuffle,at,info,aimed,cloud,zips,box,small:small(),world:sel<0,people:PEOPLE,months:MONTHS,health:HEALTH,life:LIFE,ads:ADS,repos:REPOS,meta:META,inn:sel>=0?' in '+Scenes.nameIn(D.countries[sel]):'',who:sel>=0?all.filter(i=>Pt.c[i]==sel):all});X.ents=Scenes.people(X)}
function scene(k){
  k=Math.max(0,Math.min(scenes.length-1,k));let s=cache.get(k);if(s)return s;
  const f=scenes[k],out=new Float32Array(NP*4),hue=new Float32Array(NP*2);for(let i=0;i<NP;i++)hue[i*2+1]=i<N?Pt.c[i]:-9;
  X.scene=f;const L=f.lay(X,out,hue),unit0=f._u;f._u=f.unit;s={out,hue,labels:L,globe:!!f.globe,drift:f.globe?.25:f.drift??1,play:f.play,cells:f.cells};
  if(gl){s.b=upload(gl.createBuffer(),out);s.h=upload(gl.createBuffer(),hue)}
  cache.set(k,s);if(f.unit&&f.unit!=unit0)write(k);return s;
}
// Where the letters of some words are, in the display face: points on an even grid, centred, plus the size of a dot.
function glyphs(words,w,h,most){
  const c=document.createElement('canvas'),g=c.getContext('2d',{willReadFrequently:true}),face='600 100px "Bodoni Moda",Didot,serif';g.font=face;
  const wide1=Math.max(...words.map(t=>g.measureText(t).width)),px=Math.min(w/wide1,h/(words.length*.95+.15)/100)*100,W1=c.width=Math.ceil(w),H1=c.height=Math.ceil(px*(words.length*.95+.3));
  g.font=face.replace('100px',px+'px');g.textAlign='center';g.textBaseline='middle';g.lineWidth=Math.max(1,px*.012);words.forEach((t,k)=>{const y=px*(.62+k*.95);g.fillText(t,W1/2,y);g.strokeText(t,W1/2,y)});
  const a=g.getImageData(0,0,W1,H1).data;let ink=0;for(let i=3;i<a.length;i+=4)if(a[i]>110)ink++;
  const d=Math.max(small()?1.9:2.5,Math.sqrt(ink/most*1.22)),at=[];for(let y=d/2,r=0;y<H1;y+=d*.87,r++)for(let x=r%2?d:d/2;x<W1;x+=d)if(a[(Math.floor(y)*W1+Math.floor(x))*4+3]>110&&at.length<most)at.push([x-W1/2,y-H1/2]);
  return{at,d};
}
const drop=s=>{if(gl&&s?.b){gl.deleteBuffer(s.b);gl.deleteBuffer(s.h)}};
const forget=()=>{for(const s of cache.values())drop(s);cache=new Map()};
// What is on screen right now: two scenes and how far along.
const ease=t=>t<.5?4*t*t*t:1-(-2*t+2)**3/2,clamp=(v,a=0,b=1)=>Math.max(a,Math.min(b,v));
function pose(){
  if(flight)return{A:flight.from,B:scene(flight.to),t:flight.t};
  const a=Math.floor(p),f=p-a;if(f<.002||a>=scenes.length-1){const s=scene(Math.round(p));return{A:s,B:s,t:1}}
  return{A:scene(a),B:scene(a+1),t:f};
}
// Work out the next scene and the one before while nothing else is going on, so that scrolling never waits.
const idle=window.requestIdleCallback||(f=>setTimeout(f,120));
const ahead=k=>{for(const j of[k+1,k-1])idle(()=>{if(ready&&active==k&&scenes[j])scene(j)})};
// The same path as in the shader, for one dot. Needed to pick dots, to tag one, and to start a flight from here.
function spot(i,q,M){
  const get=s=>{const o=s.out,j=i*4;if(!s.globe||i>=N)return[o[j],o[j+1],o[j+2],i>=N&&s.globe?0:o[j+3]];const a=uv[i*3],b=uv[i*3+1],c=uv[i*3+2],r=R*view.z,z=M[6]*a+M[7]*b+M[8]*c,e=clamp(z/.16);
    return[cx+(M[0]*a+M[1]*b)*r,cy-(M[3]*a+M[4]*b+M[5]*c)*r,o[j+2]*zoomSize(),o[j+3]*e*e*(3-2*e)]};
  const b=get(q.B);if(q.t>=1)return b;const a=get(q.A);if(!b[3]){b[0]=a[0];b[1]=a[1]}if(!a[3]){a[0]=b[0];a[1]=b[1]}
  const t=ease(clamp((q.t-seed[i]*.45)/.55)),dx=b[0]-a[0],dy=b[1]-a[1],k=Math.sin(Math.PI*t)*.2*(seed[i]-.35);
  return[a[0]+dx*t-dy*k,a[1]+dy*t+dx*k,a[2]+(b[2]-a[2])*t,a[3]+(b[3]-a[3])*t];
}
const zoomSize=()=>Math.sqrt(view.z)*Math.min(1,R/300+.15);
function snapshot(){const q=pose(),M=rot(),out=new Float32Array(NP*4),h=q.t<.5?q.A.hue:q.B.hue;for(let i=0;i<NP;i++){const s=spot(i,q,M);out[i*4]=s[0];out[i*4+1]=s[1];out[i*4+2]=s[2];out[i*4+3]=s[3]}return{out,hue:h.slice(),globe:false,drift:0}}
// Leave from a snapshot and land on scene k, whatever happened to the scenes in between.
function fly(from,k,secs=1.5){if(flight)drop(flight.from);if(still()){flight=null;p=goal=k;dirty=true;return}if(gl){from.b=upload(gl.createBuffer(),from.out);from.h=upload(gl.createBuffer(),from.hue)}flight={from,to:k,t:0,secs};dirty=true}

/* ---------- Layout and steps ---------- */
function layout(){
  const b=stage.getBoundingClientRect();if(!b.width||!b.height)return;W=b.width;H=b.height;dpr=Math.min(devicePixelRatio||1,2);const cw=Math.round(W*dpr),ch=Math.round(H*dpr);if(canvas.width!=cw||canvas.height!=ch){canvas.width=cw;canvas.height=ch}
  const s=small(),x0=s?14:Math.min(W*.4,24+parseFloat(getComputedStyle(steps).width))+28;box=s?{x0,y0:12,x1:W-14,y1:H-12}:{x0,y0:28,x1:W-28,y1:H-30};
  R=Math.min((box.x1-box.x0)/2,(box.y1-box.y0)/2)/1.09;cx=(box.x0+box.x1)/2;cy=(box.y0+box.y1)/2;
  forget();if(D){facts();measure();if(ready){show(true)}}dirty=true;
}
function measure(){const y=scrollY,line=stage.getBoundingClientRect();tops=[...steps.children].map(e=>e.getBoundingClientRect().top+y);const top=parseFloat(getComputedStyle(stage).top)||0;tops.line=small()?top+line.height:top;follow()}
// Scroll position in steps: 2.5 is halfway between the third and the fourth.
function follow(){if(!tops.length)return;const y=scrollY+tops.line+1;let k=0;while(k<tops.length-1&&tops[k+1]<=y)k++;const next=tops[k+1],pos=clamp(k+(next?(y-tops[k])/(next-tops[k]):0),0,tops.length-1);goal=Math.floor(pos)+Shapes.hold(pos%1);
  root.style.setProperty('--done',tops.length>1?pos/(tops.length-1):0);dirty=true}
const textOf=k=>{X.scene=scenes[k];return scenes[k].text(X)};
function write(k){const e=steps.children[k];if(!e)return;const t=textOf(k);const set=(q,v)=>{const n=e.querySelector(q);if(n.textContent!=v)n.textContent=v;n.hidden=!v};set('h2',t.h);set('.sub',t.s);set('.note',t.n)}
const out_=(u,t,c='')=>`<a ${c?`class="${c}" `:''}href="${esc(u)}" target="_blank" rel="noopener">${t}</a>`;
const who=n=>`<ul class="who">${Author.links.slice(0,n).map(([t,h,u],k)=>`<li>${out_(u,`<b>${esc(t)}</b> <span>${esc(h)}</span>`,k?'':'first')}</li>`).join('')}</ul>`;
const refs=l=>`<ul class="refs">${l.map(([t,h,u])=>`<li>${out_(u,esc(t))} <span>${esc(h)}</span></li>`).join('')}</ul>`;
function chapters(keep){   // the text of one story, in the order the dots tell it
  const id=keep?scenes[active]?.id:null;const all=Stories[NAMES[story]];scenes=Scenes.steps(X,NAMES[story]);X.cut=scenes.length<all.length-2;const next=NAMES[(story+1)%NAMES.length];
  steps.innerHTML=scenes.map((s,k)=>`<section class="step" data-k="${k}"><div><h2></h2><p class="sub"></p><p class="note"></p>${s.links?who():''}${s.refs?refs(s.refs):''}${s.end?`<div class="act">${s.links?'':'<button data-do="countries">Pick a country</button><button data-do="dates">Change the dates</button>'}<button data-do="next">Next story: ${TITLE[next]}</button></div>`:''}</div></section>`).join('');
  scenes.forEach((s,k)=>write(k));const k=id?scenes.findIndex(s=>s.id==id):0;active=-1;return Math.max(0,k);
}
const stepTop=k=>tops[k]-tops.line;
function show(again){   // labels and focus follow the step that is closest
  const k=flight?flight.to:Math.round(p);if(k==active&&!again)return;active=k;[...steps.children].forEach((e,i)=>e.classList.toggle('on',i==k));
  const s=scene(k),f=scenes[k];canvas.classList.toggle('flat',!s.globe);stage.classList.toggle('flat',!s.globe);canvas.setAttribute('aria-label',(s.globe?'Globe of advertisers. Drag or use the arrow keys to turn it. ':'')+textOf(k).h);hideTip();label(s);ahead(k);
}
function label(s){
  if(s.globe){const l=order.filter(i=>D.countries[i].n).slice(0,34);if(sel>=0&&!l.includes(sel))l.unshift(sel);labels.innerHTML=l.map(i=>`<span class="pl" data-i="${i}">${esc(D.countries[i].name)}</span>`).join('');return}
  const c=['ink','la','cu','it','mute','mark'];
  labels.innerHTML=s.labels.map(l=>l.link?`<a class="pic" tabindex="-1" target="_blank" rel="noopener" href="${esc(l.link)}" style="left:${l.x}px;top:${l.y}px;width:${l.w}px;height:${l.h}px;padding-top:${l.top}px"><b>${esc(l.t)}</b>${l.s?`<span>${esc(l.s)}</span>`:''}</a>`:l.line?`<i class="ln" style="left:${l.x}px;top:${l.y}px;height:${l.h}px"></i>`:l.box?`<i class="bx" style="left:${l.x-4}px;top:${l.y-3}px;width:${l.w+8}px;height:${l.h+6}px"></i>`:l.a=='row'?`<span class="row" style="left:${l.x}px;top:${l.y}px;width:${l.w}px"><b>${esc(l.t)}</b><span>${esc(l.s)}</span></span>`
    :`<span class="${l.a}" style="left:${l.x}px;top:${l.y}px${l.w?`;max-width:${l.w}px`:''}">${l.t?`<b>${l.c!==undefined?`<i class="key" style="background:var(--${c[l.c]})"></i>`:''}${esc(l.t)}</b>`:''}${l.s?`<span>${esc(l.s)}</span>`:''}</span>`).join('');
}
const listDays=(l,max=4)=>{const runs=[];for(const d of l){const q=runs[runs.length-1];if(q&&addDays(q[1],1)==d)q[1]=d;else runs.push([d,d])}
  const t=runs.slice(-max).map(([a,b])=>a==b?dm(a):a.slice(0,7)==b.slice(0,7)?`${+a.slice(8)}–${dm(b)}`:`${dm(a)} – ${dm(b)}`);return(runs.length>max?`${runs.length-max} earlier gaps, `:'')+(t.length>1?t.slice(0,-1).join(', ')+' and '+t[t.length-1]:t[0]||'')};
function placeLabels(M){
  const done=[],hits=b=>done.some(q=>b[0]<q[2]&&b[2]>q[0]&&b[1]<q[3]&&b[3]>q[1]);for(const e of labels.children){const i=+e.dataset.i,c=D.countries[i];if(!c)continue;const v=unit(c.lon,c.lat),x=cx+(M[0]*v[0]+M[1]*v[1]+M[2]*v[2])*R*view.z,y=cy-(M[3]*v[0]+M[4]*v[1]+M[5]*v[2])*R*view.z,z=M[6]*v[0]+M[7]*v[1]+M[8]*v[2],w=e._w??=e.offsetWidth;
    const on=i==sel,b=[x-w/2-4,y-10,x+w/2+4,y+10],ok=z>.3&&(on||done.length<9*view.z&&!hits(b))&&b[0]>box.x0-20&&b[2]<W&&y>8&&y<H-8;
    if(ok)done.push(b);e.style.opacity=ok?1:0;e.classList.toggle('on',on);e.style.transform=`translate(${x-w/2}px,${y-9}px)`}
}

/* ---------- Frame loop ---------- */
let last=0,odd=0;
function frame(t){
  requestAnimationFrame(frame);const real=Math.min(1,(t-last)/1e3||.016),dt=Math.min(.05,real);last=t;if(document.hidden||!ready)return;now=t/1e3;const st=still(),g=scene(active).globe;
  if(view.to){const k=st?1:1-Math.exp(-dt*4.6);let d=((view.to[0]-view.lon+540)%360)-180;view.lon+=d*k;view.lat+=(view.to[1]-view.lat)*k;if(Math.abs(d)<.05&&Math.abs(view.to[1]-view.lat)<.05)view.to=null;dirty=true}
  else if(!dragging&&(Math.abs(view.vx)>.4||Math.abs(view.vy)>.4)){view.lon+=view.vx*dt;view.lat=clamp(view.lat+view.vy*dt,-80,80);const f=Math.exp(-dt*3.4);view.vx*=f;view.vy*=f;dirty=true}
  else if(view.idle&&!st&&g&&!hover){view.lon+=dt*2.2;dirty=true}
  if(Math.abs(view.tz-view.z)>.002){view.z+=(view.tz-view.z)*(st?1:1-Math.exp(-dt*9));dirty=true}
  const want=sel>=0?1:0;if(Math.abs(selAmt-want)>.004){selAmt+=(want-selAmt)*(st?1:1-Math.exp(-dt*8));dirty=true}
  if(Math.abs(hand.on-hand.want)>.004){hand.on+=(hand.want-hand.on)*(1-Math.exp(-dt*(hand.want?10:4)));dirty=true}
  if(flight){flight.t=Math.min(1,flight.t+real/flight.secs);dirty=true;if(flight.t>=1){p=flight.to;drop(flight.from);flight=null}}
  else if(st){const k=Math.round(goal);if(k!=p){p=k;dirty=true}}
  else if(Math.abs(goal-p)>1.7)fly(snapshot(),Math.round(goal),1.1);
  else if(goal!=p){const d=goal-p;p=Math.abs(d)<.0015?goal:p+d*(1-Math.exp(-dt*9));dirty=true}
  show();const settled=flight?flight.t>.8:Math.abs(p-active)<.2;labels.classList.toggle('off',!settled&&!st);
  if(!dirty&&(st||(odd=!odd)))return;dirty=false;draw();   // when only the floating is left, every other frame will do
}
function draw(){
  if(!ready)return;const M=rot(),q=pose();if(!gl)return flat(q,M);
  const MT=[M[0],M[3],M[6],M[1],M[4],M[7],M[2],M[5],M[8]],r=R*view.z,T=q.t,e=T<.5?2*T*T:1-(2-2*T)**2/2,vis=(q.A.globe?1-e:0)+(q.B.globe?e:0);
  gl.viewport(0,0,canvas.width,canvas.height);gl.clearColor(0,0,0,0);gl.clear(gl.COLOR_BUFFER_BIT);gl.enable(gl.BLEND);gl.blendFunc(gl.ONE,gl.ONE_MINUS_SRC_ALPHA);
  if(lvao&&vis>.01){gl.useProgram(ink.p);const u=ink.u;gl.uniformMatrix3fv(u.uM,false,MT);gl.uniform2f(u.uC,cx,cy);gl.uniform2f(u.uRes,W,H);gl.uniform1f(u.uR,r);gl.uniform1f(u.uVis,vis*(sel>=0?1-.35*selAmt:1));gl.uniform3fv(u.uInk,pal.slice(0,3));gl.bindVertexArray(lvao);gl.drawArrays(gl.LINES,0,ln)}
  gl.useProgram(dots.p);const u=dots.u;gl.bindVertexArray(vao);point(0,3,fixed.uv);point(5,1,fixed.seed);point(1,4,q.A.b);point(2,2,q.A.h);point(3,4,q.B.b);point(4,2,q.B.h);
  gl.uniformMatrix3fv(u.uM,false,MT);gl.uniform2f(u.uC,cx,cy);gl.uniform2f(u.uRes,W,H);gl.uniform2f(u.uG,q.A.globe?1:0,q.B.globe?1:0);const f=calm.matches?0:1;gl.uniform2f(u.uD,q.A.drift*f,q.B.drift*f);gl.uniform1f(u.uTime,now%3600);gl.uniform3f(u.uHand,hand.x,hand.y,hand.on);gl.uniform2f(u.uPlay,q.A.play?1:0,q.B.play?1:0);
  gl.uniform1f(u.uR,r);gl.uniform1f(u.uZ,zoomSize());gl.uniform1f(u.uT,T);gl.uniform1f(u.uDpr,dpr);gl.uniform1f(u.uSel,sel);gl.uniform1f(u.uSelAmt,selAmt);gl.uniform1f(u.uPin,pin);gl.uniform3fv(u['uPal[0]'],pal);gl.drawArrays(gl.POINTS,0,NP);
  after(q,M);
}
function after(q,M){if(scene(active).globe)placeLabels(M);
  if(pin>=0){const s=spot(pin,q,M);tag.hidden=s[3]<.02;if(!tag.hidden){const w=tag.offsetWidth;tag.style.transform=`translate(${clamp(s[0]-w/2,6,W-w-6)}px,${clamp(s[1]+s[2]/2+8,6,H-44)}px)`}}else tag.hidden=true}
function flat(q,M){   // no WebGL: the same scenes, drawn once per step
  const c=canvas.getContext('2d');if(!c)return;c.setTransform(dpr,0,0,dpr,0,0);c.clearRect(0,0,W,H);for(let i=0;i<NP;i++){const s=spot(i,q,M);if(s[3]<.01)continue;const h=q.B.hue[i*2]*3,k=i==pin?15:h;c.globalAlpha=s[3]*(sel>=0&&q.B.hue[i*2+1]!=sel?.13:1);c.fillStyle=`rgb(${pal.slice(k,k+3).map(v=>v*255)})`;c.beginPath();c.arc(s[0],s[1],Math.max(.5,s[2]/2),0,7);c.fill()}c.globalAlpha=1;after(q,M)}

/* ---------- Moving between stories ---------- */
const address=()=>{const u=new URLSearchParams(),last=per.to==META.last,n=per.n;if(!(last&&n==30)){if(last&&[7,90,365].includes(n))u.set('days',n);else{u.set('from',per.from);u.set('to',per.to)}}if(sel>=0)u.set('country',D.countries[sel].cc);const s=u.toString();history.replaceState(null,'',location.pathname+(s?'?'+s:'')+(story||location.hash?'#'+NAMES[story]:''))};
function go(name){const k=NAMES.indexOf(name);if(k<0)return;if(!ready){story=k;return}const from=snapshot();story=k;mark();forget();facts();chapters();scrollTo({top:0,behavior:'instant'});measure();p=goal=0;view.tz=sel>=0?2:1;fly(from,0);show(true);address();panel()}
const mark=()=>document.querySelectorAll('nav button').forEach(b=>{const on=b.dataset.lens==NAMES[story],n=b.parentNode;b.setAttribute('aria-current',on);if(on&&n.scrollWidth>n.clientWidth)n.scrollLeft=b.offsetLeft-n.offsetLeft-(n.clientWidth-b.offsetWidth)/2});
steps.addEventListener('click',e=>{const d=e.target.closest('[data-do]')?.dataset.do;if(d=='next')go(NAMES[(story+1)%NAMES.length]);if(d=='countries'){if(sel>=0)choose(-1);drawer(true)}if(d=='dates')dates(true)});
addEventListener('scroll',follow,{passive:true});

/* ---------- Pointer ---------- */
const hand={x:-999,y:-999,on:0,want:0};   // the pointer, for scenes that react to it
const onGlobe=()=>ready&&!flight&&scene(active).globe;
let dragging=false,hover=false,moved=0,px=0,py=0,pt=0;
canvas.addEventListener('pointerdown',e=>{if(!onGlobe())return;dragging=true;moved=0;px=e.clientX;py=e.clientY;pt=e.timeStamp;view.vx=view.vy=0;view.to=null;view.idle=false;canvas.setPointerCapture(e.pointerId);canvas.classList.add('drag');hideTip()});
canvas.addEventListener('pointermove',e=>{const b=canvas.getBoundingClientRect();hand.x=e.clientX-b.left;hand.y=e.clientY-b.top;hand.want=scenes[active]?.play&&!calm.matches?1:0;if(hand.want)dirty=true;if(dragging){const dx=e.clientX-px,dy=e.clientY-py,k=57.3/(R*view.z),dt=Math.max(.008,(e.timeStamp-pt)/1e3);moved+=Math.abs(dx)+Math.abs(dy);view.lon-=dx*k;view.lat=Math.max(-80,Math.min(80,view.lat+dy*k));view.vx=view.vx*.6-dx*k/dt*.4;view.vy=view.vy*.6+dy*k/dt*.4;px=e.clientX;py=e.clientY;pt=e.timeStamp;dirty=true}else if(e.pointerType!='touch')probeAt(e)});
const up=e=>{canvas.classList.remove('drag');const was=dragging;dragging=false;if(e.type=='pointercancel')return;if(was&&moved>=6)return;if(was)view.vx=view.vy=0;const q=pick(e);if(!q){if(sel>=0&&onGlobe())choose(-1);return}if(q.file)choose(q.file[3]);else if(['map','countries','person','amounts'].includes(scenes[active].id)&&Pt.c[q.i]!=sel)choose(Pt.c[q.i],false);else{follow1(q.i);showTip(q)}};
canvas.addEventListener('pointerup',up);canvas.addEventListener('pointercancel',up);
canvas.addEventListener('pointerleave',()=>{hover=false;hand.want=0;hideTip()});
let raf=0;const probeAt=e=>{hover=true;if(raf)return;raf=requestAnimationFrame(()=>{raf=0;const p=pick(e);if(p)showTip(p,e);else hideTip()})};
canvas.addEventListener('wheel',e=>{if(!onGlobe()||!e.ctrlKey)return;   // a plain wheel scrolls the story, pinching zooms
  e.preventDefault();view.idle=false;view.tz=Math.max(1,Math.min(9,view.tz*Math.exp(-e.deltaY*.0022)));dirty=true},{passive:false});
$('#zin').onclick=()=>{view.idle=false;view.tz=Math.min(9,view.tz*1.6)};$('#zout').onclick=()=>view.tz=Math.max(1,view.tz/1.6);
canvas.addEventListener('keydown',e=>{const k={ArrowLeft:[-12,0],ArrowRight:[12,0],ArrowUp:[0,10],ArrowDown:[0,-10]}[e.key];if(k&&onGlobe()&&(k[0]||e.shiftKey)){e.preventDefault();view.idle=false;view.to=[view.lon+k[0],Math.max(-80,Math.min(80,view.lat+k[1]))]}else if(e.key=='Escape')choose(-1)});
function pick(e){
  if(!ready||flight||Math.abs(p-active)>.16)return null;const b=canvas.getBoundingClientRect(),x=e.clientX-b.left,y=e.clientY-b.top,s=scene(active);let best=null,bd=s.cells?6:12;
  const M=rot(),q={A:s,B:s,t:1},money=['months','overtake','eu','growth'].includes(scenes[active].id);if(money||scenes[active].mute)return null;
  for(let i=0;i<(s.cells?NP:N);i++){if(!s.out[i*4+3])continue;const[X0,Y0,z,a]=spot(i,q,M);if(a<.05)continue;const dx=X0-x,dy=Y0-y;if(dx>90||dx<-90||dy>90||dy<-90)continue;if(sel>=0&&s.hue[i*2+1]!=sel&&!s.globe)continue;
    const d=Math.max(0,Math.hypot(dx,dy)-z/2)+z*.01;if(d<bd){bd=d;best=s.cells?{file:s.cells[i],x:X0,y:Y0}:{i,x:X0,y:Y0}}}
  return best;
}
let tipFor=-1;const amount=i=>Pt.kind[i]==1?'100 or less in local currency':Pt.kind[i]==2?'amount not convertible':usd(Pt.u[i]);
const about=i=>{if(!info)return'';const l=[];if(Pt.k[i]!=9)l.push(KIND1[Pt.k[i]]);if(Pt.f[i]>=0)l.push(`about ${num(Pt.f[i])} followers`);if(Pt.b[i]>=0)l.push(`page from ${2004+Math.floor(Pt.b[i]/12)}`);if(Pt.r[i]>0)l.push(`renamed ${Pt.r[i]==1?'once':Pt.r[i]+' times'}`);return l.length?'<br>'+esc(l.join(', ')):''};
function showTip(q){
  if(q.file){const f=q.file;tip.innerHTML=`<b>${esc(D.countries[f[3]].name)}</b>${WN[f[0]].replace('files','file')} for ${dmy2(D.days[f[2]])}`}
  else{const i=q.i,c=D.countries[Pt.c[i]],id=Pt.id[i],nm=nameOf(id);tipFor=id;if(nm===undefined)loadNames([id]).then(()=>{if(!tip.hidden&&tipFor==id)showTip(q)}).catch(()=>{});
    tip.innerHTML=`<b>${esc(nm===undefined?'Loading name':nm||'Unnamed page')}</b>${esc(c.name)}, ${amount(i)}<br>${per.tiles.length>1?'At least ':''}${num(Pt.a[i])} ad${Pt.a[i]==1?'':'s'}${Pt.g[i]<4?', '+METHOD[Pt.g[i]].toLowerCase():''}${about(i)}`}
  tip.hidden=false;const w=tip.offsetWidth,h=tip.offsetHeight,x=clamp(q.x+14,8,W-w-8),y=q.y-h-12<8?q.y+(pin>=0&&pin==q.i?64:16):q.y-h-12;tip.style.transform=`translate(${x}px,${y}px)`}
const hideTip=()=>tip.hidden=true;
// Everything after a choice is told about that country, so the scenes are laid out again.
function choose(i,flyTo=true){if(i==sel)return;face='figures';faces();const from=snapshot(),id=scenes[active].id;sel=i;view.idle=i<0;if(i>=0){const c=D.countries[i];if(flyTo)view.to=[c.lon,clamp(c.lat,-60,65)];view.tz=2}else view.tz=1;
  retell(from,id);panel();Ribbon.draw();address()}
function retell(from,id){forget();facts();const k=chapters(true);measure();if(id&&k>=0&&stepTop(k)>=0&&k!=Math.round(goal)){scrollTo({top:stepTop(k),behavior:'instant'});follow()}const to=Math.round(goal);p=goal;if(from)fly(from,to);show(true);scope()}
function scope(){const c=sel>=0?D.countries[sel]:null;$('#scope').hidden=!c;if(c)$('#scope').innerHTML=`<button data-s="open">${esc(c.name)}</button><button data-s="clear" aria-label="Back to the whole world">×</button>`}
$('#scope').onclick=e=>{const s=e.target.closest('[data-s]')?.dataset.s;if(s=='open')drawer(true);if(s=='clear')choose(-1)};
function follow1(i){pin=i;if(i<0){tag.hidden=true;dirty=true;return}tag.innerHTML=`<span>${esc(X.nm(i))}</span><button aria-label="Stop following this advertiser">×</button>`;if(onGlobe()){view.idle=false;view.to=[Pt.x[i],Pt.y[i]];view.tz=Math.max(view.tz,1.6)}dirty=true}
tag.addEventListener('click',e=>{if(e.target.closest('button'))follow1(-1)});
document.addEventListener('keydown',e=>{if(e.key!='Escape'||e.target==q)return;if(!$('#time').hidden)dates(false);else if(open)drawer(false);else if(pin>=0)follow1(-1);else if(sel>=0)choose(-1)});

/* ---------- Drawers ---------- */
let open=false,face='figures';
const faces=()=>{$('#more').setAttribute('aria-expanded',open&&face=='figures');$('#about').setAttribute('aria-expanded',open&&face=='about');side.setAttribute('aria-label',face=='about'?'About':'Figures')};
function drawer(on,what='figures'){if(on&&open&&face!=what){face=what;faces();panel();return}if(open==on)return;const back=face=='about'?'#about':'#more';open=on;if(on)face=what;side.hidden=!on;faces();if(on){panel();if(small())side.focus({preventScroll:true})}else if(side.contains(document.activeElement))$(back).focus();if(!small()&&ready){const from=snapshot();document.body.classList.toggle('open',on);layout();fly(from,Math.round(goal),1)}else document.body.classList.toggle('open',on)}
$('#more').onclick=()=>drawer(!(open&&face=='figures'));$('#about').onclick=()=>drawer(!(open&&face=='about'),'about');
function dates(on){$('#time').hidden=!on;$('#whenbtn').setAttribute('aria-expanded',on);if(on){Ribbon.draw();$('#presets button')?.focus({preventScroll:true})}else $('#whenbtn').focus({preventScroll:true})}
$('#whenbtn').onclick=()=>dates($('#time').hidden);$('#timeclose').onclick=()=>dates(false);
/* ---------- Side panel ---------- */
const bar=(l,v,w,c)=>`<div class="bar"><span title="${esc(l)}">${esc(l)}</span><span>${v}</span><i style="--w:${Math.max(.5,w*100)}%${c?`;--c:var(--${c})`:''}"></i></div>`;
const aim=o=>o.m?`<h4>How the money is aimed</h4>${[['Lookalike audiences',o.m[0],'la'],['Custom audiences',o.m[1],'cu'],['Uploaded customer lists',o.m[2],'cu'],['Interests and behaviours',o.m[3],'it']].map(r=>bar(r[0],pc(r[1]),r[1],r[2])).join('')}<p class="s">Share of spend on ads that used each method. One ad can use several.</p>`:'';
const ages=o=>o.age?`<h4>Ages the ads could reach</h4><div class="ages" role="img" aria-label="Share of spend open to each age: ${pc(o.age[5])} at 18, ${pc(o.age[22])} at 35, ${pc(o.age[52])} at 65 and over">${o.age.map((v,i)=>`<i style="--h:${v*100}%" title="Age ${i==52?'65 and over':13+i}: ${pc(v)} of spend"></i>`).join('')}</div><div class="agex"><span>13</span><span>26</span><span>39</span><span>52</span><span>65+</span></div>`:'';
const ints=o=>o.int?.[0]?.[1]>0?`<h4>Interests with the most money behind them</h4>${o.int.filter(r=>r[1]>0).map(r=>bar(r[0],usd(r[1]),r[1]/o.int[0][1],'it')).join('')}`:'';
function filesOf(i){const f=D.files[i];return f?`<h4>Targeting files, ${dm(D.days[0])} to ${dm(D.days[D.days.length-1])}</h4>${WIN.map((w,k)=>f[w]?`<div class="s">${WN[k]}, ${num(f[w].n)} archived in all</div><div class="strip" role="img" aria-label="${WN[k]}: ${[...f[w].b].filter(c=>c=='1').length} of ${D.days.length} days present">${[...f[w].b].map((c,d)=>`<i class="${c=='1'?'':'o'}" title="${dm(D.days[d])}: ${c=='1'?'archived':'no file'}"></i>`).join('')}</div>`:'').join('')}`:''}
const how=()=>{const t=per.tiles.length;return`${t>1?`Added up from ${t} reports, because Meta only publishes fixed periods. Amounts of “100 or less” in any one report count as zero, so totals usually run a few percent low.`:'Amounts Meta reports as “100 or less” count as zero.'}${per.gaps.length?` No report covers ${listDays(per.gaps)}.`:''}`};
const top=(l)=>{const id=l.map(i=>Pt.id[i]);if(id.some(x=>nameOf(x)===undefined))loadNames(id).then(()=>panel(true)).catch(()=>{});return l.map(i=>bar(nameOf(Pt.id[i])??'Loading name',usd(Pt.u[i]),Pt.u[i]/Pt.u[l[0]])).join('')};
function panel(keep){
  if(!D||!open)return;const at=side.scrollTop;draw2();requestAnimationFrame(()=>side.scrollTop=keep===true?at:0)}
function draw2(){const lens=story;const shut='<button class="shut" id="shut" aria-label="Close">×</button>';face=='about'?about1():body(lens);side.insertAdjacentHTML('afterbegin',shut);$('#shut').onclick=()=>drawer(false)}
function about1(){const m=META,a=HEALTH.archive;side.innerHTML=`<h3>${esc(Author.name)}</h3><p>${esc(Author.role)}</p>${who()}
  <h4>About this archive</h4><p>Meta publishes who runs political and issue ads, what they spend and whom they aim at, but only for the latest days. This archive keeps those files: ${num(a.targeting)} on targeting and ${num(a.reports)} on spending so far. The page is updated four times a day.</p>
  <h4>Get the data</h4>${refs(Author.data)}<h4>Research</h4>${refs(Author.papers.map(p=>[p[1],p[2],p[3]]))}<h4>R packages</h4>${refs(Author.packages)}<h4>Other trackers</h4>${refs(Author.trackers)}
  <p class="s" style="margin-top:26px">Currently on this page: reports from ${dmy(m.first)} to ${dmy(m.last)}${LIFE?`, and lifetime spending up to ${dmy(LIFE.end)}`:''}. Not affiliated with Meta.</p>`}
function body(lens){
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
  const w=D.world,A=D.countries.filter(c=>c.n).sort((a,b)=>b.u-a.u);
  const list=`<h4>All countries</h4><table><thead><tr><th>Country</th><th>Spend</th><th>Advertisers</th></tr></thead><tbody>${A.map(c=>`<tr><td><button data-cc="${c.cc}">${esc(c.name)}</button></td><td>${c.nofx&&!c.u?'n/a':usd(c.u)}</td><td>${num(c.n)}</td></tr>`).join('')}</tbody></table>`;
  side.innerHTML=`<h3>${w.active} countries</h3><div class="fig">${usd(w.u)}</div><p class="s">At least, ${per.label}. ${num(w.n)} advertisers ran ${per.tiles.length>1?'at least ':''}${num(w.ads)} ads.</p>${lens==2?aim(w)+ages(w)+ints(w)+list:list+aim(w)+ages(w)+ints(w)}<p class="s" style="margin-top:26px">${how()} Converted to dollars at the exchange rates of the time. Built from <a href="https://github.com/favstats/meta_ad_reports2">meta_ad_reports2</a> and <a href="https://github.com/favstats/meta_ad_targeting">meta_ad_targeting</a>. Not affiliated with Meta.</p>`;
}
side.addEventListener('click',e=>{const b=e.target.closest('[data-cc]');if(b)choose(D.countries.findIndex(c=>c.cc==b.dataset.cc))});
/* ---------- Search ---------- */
const q=$('#q'),hits=$('#hits');if(small())q.placeholder='Search';let res=[],cur=0;
const drawHits=()=>{hits.hidden=!res.length;q.setAttribute('aria-expanded',!hits.hidden);hits.innerHTML=res.map((r,k)=>`<li role="option" id="h${k}" aria-selected="${k==cur}" data-k="${k}"><span>${esc(r.t)}</span><span>${esc(r.s)}</span></li>`).join('');if(res.length)q.setAttribute('aria-activedescendant','h'+cur);else q.removeAttribute('aria-activedescendant')};
q.addEventListener('focus',()=>everyName());
q.addEventListener('input',()=>{const s=q.value.trim().toLowerCase();res=[];cur=0;if(s&&D){D.countries.forEach((c,i)=>{if(c.name.toLowerCase().includes(s)||c.cc.toLowerCase()==s)res.push({t:c.name,s:c.n?usd(c.u):'no reports in this period',c:i,k:c.name.toLowerCase().startsWith(s)?0:1})});res.sort((a,b)=>a.k-b.k);res=res.slice(0,4);
  if(s.length>1){for(let i=0;i<N&&res.length<9;i++){const t=nameOf(Pt.id[i]);if(t&&t.toLowerCase().includes(s))res.push({t,s:`${D.countries[Pt.c[i]].name}, ${Pt.kind[i]==1?'≤100':Pt.kind[i]==2?'n/a':usd(Pt.u[i])}`,p:i})}if(!allNames&&res.length<9)res.push({t:'Loading more advertiser names',s:''})}
  if(!res.length)res=[{t:'Nothing matches. Try a shorter word.',s:''}]}drawHits()});
const take=r=>{if(!r||(r.c===undefined&&r.p===undefined))return;res=[];drawHits();q.value='';q.blur();if(r.p!==undefined){if(sel>=0&&sel!=Pt.c[r.p])choose(-1);follow1(r.p)}else choose(r.c)};
q.addEventListener('keydown',e=>{if(e.key=='ArrowDown'||e.key=='ArrowUp'){e.preventDefault();cur=(cur+(e.key=='ArrowDown'?1:-1)+res.length)%Math.max(1,res.length);drawHits()}else if(e.key=='Enter')take(res[cur]);else if(e.key=='Escape'){res=[];drawHits()}});
hits.addEventListener('pointerdown',e=>{const l=e.target.closest('li');if(l){e.preventDefault();take(res[+l.dataset.k])}});q.addEventListener('blur',()=>setTimeout(()=>{hits.hidden=true},120));
/* ---------- Start ---------- */
document.querySelectorAll('nav button').forEach(b=>b.onclick=()=>go(b.dataset.lens));
addEventListener('hashchange',()=>go(location.hash.slice(1)||'spend'));
new MutationObserver(paint).observe(root,{attributes:true,attributeFilter:['data-theme']});matchMedia('(prefers-color-scheme:dark)').addEventListener('change',paint);
async function load(f){const r=await fetch(f);if(!r.ok)throw Error(`${f} answered ${r.status}`);if(!f.endsWith('.gz'))return r.json();
  const b=await r.arrayBuffer(),h=new Uint8Array(b,0,2);   // some servers unpack .gz files on the way
  return JSON.parse(h[0]==31&&h[1]==139?await new Response(new Blob([b]).stream().pipeThrough(new DecompressionStream('gzip'))).text():new TextDecoder().decode(b))}
const kept=new Map(),get=f=>{if(!kept.has(f))kept.set(f,load(f).catch(e=>{kept.delete(f);throw e}));return kept.get(f)};
const names=new Map();let allNames=false;const nameOf=id=>names.get(Math.floor(id/META.block))?.[id%META.block];
const loadNames=ids=>Promise.all([...new Set(ids.map(i=>Math.floor(i/META.block)))].map(async b=>{if(!names.has(b))names.set(b,await get(`data/n/${b}.json.gz`))}));
const everyName=()=>{if(!Pt||allNames)return;const for_=Pt;loadNames(Pt.id).then(()=>{if(Pt==for_)allNames=true;if(document.activeElement==q&&q.value)q.dispatchEvent(new Event('input'))}).catch(()=>{})};
// Names arrive in blocks. Ask for all that a story mentions at once, then write its text again.
let asked=new Set(),asking=0;const wantName=id=>{asked.add(id);asking||=setTimeout(async()=>{const l=[...asked];asked=new Set();asking=0;try{await loadNames(l)}catch{return}scenes.forEach((s,k)=>write(k));const k=scenes.findIndex(s=>s.id=='ten');if(cache.has(k)){drop(cache.get(k));cache.delete(k);if(active==k)show(true)}if(pin>=0&&l.includes(Pt.id[pin]))follow1(pin);dirty=true},20)};
/* ---------- Period ---------- */
const mix=(i,k)=>{let h=Math.imul(i+1,0x9E3779B1)^Math.imul(k+7,0x85EBCA6B);h^=h>>>15;h=Math.imul(h,0x2C1B3C6D);h^=h>>>12;return(h>>>0)/4294967296};   // same advertiser, same spot
const words=(from,to)=>{const n=between(from,to)+1;return from==to?`on ${dmy(to)}`:n==between(from,META.last)+1&&[7,30,90,365].includes(n)?`in the ${n==365?'year':n+' days'} to ${dmy(to)}`:`from ${from.slice(0,4)==to.slice(0,4)?dm(from):dmy2(from)} to ${dmy2(to)}`};
let turn=0;
async function setPeriod(from,to,push=true){
  if(from>to)[from,to]=[to,from];from=from<META.first?META.first:from;to=to>META.last?META.last:to<META.first?META.first:to;if(from>to)from=to;
  const c=cover(META.reports,from,to);
  if(!c.tiles.length){   // nothing to show: stay where we are, or start with the latest 30 days
    if(!per)await setPeriod(addDays(META.last,-29),META.last,false);else Ribbon.set(per.from,per.to);
    dates(true);Ribbon.say(`There are no spending reports for those dates on this page. It covers ${dmy(META.first)} to ${dmy(META.last)}.`);return}
  const me=++turn,snaps=snapshots(META.targeting,from,to);Ribbon.set(from,to);Ribbon.busy(0,1);
  let done=0;const all=c.tiles.length+snaps.length,tick=x=>{if(me==turn)Ribbon.busy(++done,all);return x};
  try{
    const[rep,tar]=await Promise.all([Promise.all(c.tiles.map(t=>get(`data/r/${t.days}/${t.end}.json.gz`).then(tick))),Promise.all(snaps.map(d=>get(`data/t/${d}.json.gz`).then(tick)))]);
    if(me!=turn)return;const points=combine(rep,META.pages,PLACES.map(p=>p.cc)),[extra,l]=await Promise.all([pageInfo(points.id),lifetimes(points.id)]);if(me!=turn)return;points.life=l;
    per={from,to,n:between(from,to)+1,tiles:c.tiles,gaps:c.gaps,snaps,label:words(from,to)};build(points,extra,tar);Ribbon.busy(1,1);Ribbon.done();
    when();if(push)address()
  }catch(e){if(me!=turn)return;console.error(e);Ribbon.busy(1,1);if(per){dates(true);Ribbon.set(per.from,per.to);Ribbon.say(`Could not load that period: ${e.message}. Try again.`)}else throw e}
}
const when=()=>{const n=per.n;$('#whenbtn').innerHTML=`<span>${n==1?dmy2(per.to):[7,30,90,365].includes(n)?`${n==365?'1 year':n+' days'} to ${dmy2(per.to)}`:`${per.from.slice(0,4)==per.to.slice(0,4)?dm(per.from):dmy2(per.from)} to ${dmy2(per.to)}`}</span>`};
function build(points,extra,tar){
  const was=ready?{...snapshot(),at,id:scenes[active].id}:null,pinned=pin>=0?Pt.id[pin]:-1;
  Pt=Object.assign(points,extra);N=Pt.id.length;allNames=false;hideTip();at=new Map(Pt.id.map((id,i)=>[id,i]));info=!!extra;
  // method per advertiser: the newest targeting file that has it
  const g=new Int8Array(META.pages).fill(4);for(const f of tar)for(const k in f)for(let j=0,p=0;f[k].i&&j<f[k].i.length;j++){p+=f[k].i[j];if(g[p]==4)g[p]=+f[k].g[j]}
  Pt.g=Pt.id.map(i=>g[i]);
  // the same for whom the ads were meant for; files from before December 2026 may lack this
  const has=tar.filter(f=>f.ZZ?.cloud),codes={s:3,l:9,o:9,x:9,h:-1},got={};for(const k in codes)got[k]=new Int8Array(META.pages).fill(codes[k]);cloud=has[0]?.ZZ.cloud||[];zips=has[0]?.ZZ.zips.id?.map((id,k)=>[id,has[0].ZZ.zips.n[k]])||[];aimed=has.length>0;
  const seen=new Uint8Array(META.pages);for(const f of has){const like=f.ZZ.cloud.map(n=>cloud.indexOf(n));for(const k in f){const c=f[k];if(!c.s||!c.i)continue;for(let j=0,q=0;j<c.i.length;j++){q+=c.i[j];if(seen[q])continue;seen[q]=1;got.s[q]=+c.s[j];got.l[q]=+c.l[j];got.o[q]=+c.o[j];got.x[q]=+c.x[j];got.h[q]=c.h[j]=='.'?-1:like[c.h.charCodeAt(j)-97]}}}
  Pt.s=Pt.id.map(i=>got.s[i]);Pt.l=Pt.id.map(i=>got.l[i]);Pt.o=Pt.id.map(i=>got.o[i]);Pt.x_=Pt.id.map(i=>got.x[i]);Pt.h=Pt.id.map(i=>got.h[i]);
  const C=PLACES.map(p=>({cc:p.cc,name:p.name,lon:p.lon,lat:p.lat,u:0,n:0,ads:0,top:[],miss:0,nofx:false}));
  for(let i=0;i<N;i++){const c=C[Pt.c[i]];c.u+=Pt.u[i];c.n++;c.ads+=Pt.a[i];if(Pt.kind[i]==2)c.nofx=true;if(c.top.length<6&&Pt.u[i]>0)c.top.push(i)}
  for(const t of per.tiles)for(const cc of t.missing?t.missing.split(' '):[]){const c=C.find(x=>x.cc==cc);if(c)c.miss+=+t.days}
  const sum=(o,list,world)=>{let u=0;const m=[0,0,0,0],age=new Array(53).fill(0),int=new Map();for(const f of list){if(!f?.u)continue;u+=f.u;f.m.forEach((v,j)=>m[j]+=v);f.age.forEach((v,j)=>age[j]+=v);if(!world)f.int?.n.forEach((n,j)=>int.set(n,(int.get(n)||0)+f.int.s[j]))}
    for(const f of world||[])f?.int.n.forEach((n,j)=>int.set(n,(int.get(n)||0)+f.int.s[j]));
    if(u){o.m=m.map(v=>v/u);o.age=age.map(v=>Math.min(1,v/u));o.int=[...int].sort((a,b)=>b[1]-a[1]).slice(0,6)}return o};
  for(const c of C)sum(c,tar.map(f=>f[c.cc]));const A=C.filter(c=>c.n);
  D={countries:C,world:sum({u:A.reduce((s,c)=>s+c.u,0),n:Scenes.uniq({Pt},Pt.id.map((_,i)=>i)),ads:A.reduce((s,c)=>s+c.ads,0),active:A.length},tar.flatMap(f=>Object.values(f)),tar.map(f=>f.ZZ))};
  order=C.map((c,i)=>i).sort((a,b)=>C[b].u-C[a].u||C[b].n-C[a].n);
  // daily files: at least 30 days, up to the day after the period because files are named a day later
  const lastFile=HEALTH.last,end=addDays(per.to,1)<lastFile?addDays(per.to,1):lastFile,len=Math.max(30,Math.min(per.n,400));D.days=Array.from({length:len},(_,i)=>addDays(end,i-len+1));
  D.files=C.map(c=>{const f=HEALTH.files[c.cc];if(!f)return null;const o={};for(const w of WIN){const x=f[w];if(!x)continue;const b=new Array(len).fill('0');for(const[a,z]of x.r||[]){if(z<D.days[0]||a>end)continue;for(let k=Math.max(0,between(D.days[0],a));k<=Math.min(len-1,between(D.days[0],z));k++)b[k]='1'}o[w]={b:b.join(''),st:x.st,n:x.n}}return o});
  const st=i=>WIN.map(w=>HEALTH.files[C[i].cc]?.[w]?.st);D.status={act:order.filter(i=>st(i).some(x=>x=='fresh'||x=='behind_source')),late:order.filter(i=>!st(i).some(x=>x=='fresh'||x=='behind_source')&&st(i).some(x=>x&&x!='skipped_no_source')),off:[]};
  D.status.behind=D.status.act.filter(i=>st(i).some(x=>x!='fresh'));
  D.empty=D.days.filter((d,k)=>!D.files.some(f=>f&&WIN.some(w=>f[w]?.b[k]=='1')));
  // points: advertisers, plus spare ones when there are more files to show than advertisers
  NP=Math.max(N,D.files.reduce((s,f)=>s+(f?WIN.reduce((q,w)=>q+(f[w]?f[w].b.split('1').length-1:0),0):0),0));
  uv=new Float32Array(NP*3);size=new Float32Array(NP);seed=new Float32Array(NP);Pt.x=new Float32Array(N);Pt.y=new Float32Array(N);
  for(let i=0;i<NP;i++){if(i>=N){seed[i]=mix(i,9);continue}
    const id=Pt.id[i],p=PLACES[Pt.c[i]].p,k=Math.floor(mix(id,1)*p.length/2);seed[i]=mix(id,2);
    const x=Pt.x[i]=p[k*2]/100+(mix(id,3)-.5)*.24,y=Pt.y[i]=p[k*2+1]/100+(mix(id,4)-.5)*.24;uv.set(unit(x,y),i*3);size[i]=1.3+Math.min(52,23*X.weight(Pt.u[i]))}
  shuffle=Array.from({length:NP},(_,i)=>i).sort((a,b)=>seed[a]-seed[b]);if(pinned>=0)pin=at.get(pinned)??-1;if(pin<0)tag.hidden=true;
  if(gl){fixed.uv=upload(fixed.uv??gl.createBuffer(),uv);fixed.seed=upload(fixed.seed??gl.createBuffer(),seed)}
  if(flight){drop(flight.from);flight=null}
  if(was){   // everyone who is still there travels from where they were, newcomers fade in at their new place
    const out=new Float32Array(NP*4),hue=new Float32Array(NP*2);for(let i=0;i<N;i++){const j=was.at.get(Pt.id[i]);hue[i*2+1]=Pt.c[i];if(j!==undefined){for(let k=0;k<4;k++)out[i*4+k]=was.out[j*4+k];hue[i*2]=was.hue[j*2]}}
    layout0();retell({out,hue,globe:false,drift:0},was.id)
  }else{layout0();facts();chapters();ready=true;measure();p=goal=0;   // at first the dots stand in the rosette around the globe
    const out=new Float32Array(NP*4),hue=new Float32Array(NP*2);for(let i=0;i<N;i++){const t=seed[i]*6.2832*61,r=R*(1.12+.26*Math.sin(t*7.02)*Math.cos(t*.131));out.set([cx+Math.cos(t)*r,cy+Math.sin(t)*r,1.3,.55],i*4);hue[i*2+1]=Pt.c[i]}
    if(sel>=0){const c=D.countries[sel];view.idle=false;view.lon=c.lon;view.lat=clamp(c.lat,-60,65);view.tz=2}fly({out,hue,globe:false,drift:0},0,2.6);show(true);scope()}
  panel();dirty=true;
}
const layout0=()=>{const r=ready;ready=false;layout();ready=r};
// What Facebook says about the pages, for the advertisers of one period. The page also works without it.
async function pageInfo(ids){
  if(!META.info)return null;try{const b=[...new Set(ids.map(i=>Math.floor(i/META.block)))],l=await Promise.all(b.map(k=>get(`data/q/${k}.json.gz`))),q=new Map(b.map((k,j)=>[k,l[j]]));
    const take=(k,none)=>ids.map(i=>q.get(Math.floor(i/META.block))[k][i%META.block]??none);return{f:take('f',-1),b:take('b',-1),r:take('r',-1),p:take('p',0),k:take('k','9'),v:take('v','9')}}catch(e){console.warn('No page info:',e.message);return null}
}
// What each of them has spent since the archive began.
async function lifetimes(ids){if(!META.life||!LIFE)return null;try{const b=[...new Set(ids.map(i=>Math.floor(i/META.block)))],l=new Map(await Promise.all(b.map(async k=>[k,await get(`data/l/${k}.json.gz`)])));return ids.map(i=>l.get(Math.floor(i/META.block))[i%META.block]??-1)}catch(e){console.warn('No lifetime spending:',e.message);return null}}
(async()=>{
  try{
    history.scrollRestoration='manual';if(gl){dots=prog(VS,FS);ink=prog(LV,LF);vao=gl.createVertexArray();load('land.json').then(l=>{engrave(l);dirty=true})}
    let u;[META,HEALTH,PLACES,PEOPLE,MONTHS,LIFE,ADS,REPOS]=await Promise.all([load('data/meta.json'),load('data/health.json.gz'),load('places.json'),load('people.json').catch(()=>null),...['m','l','a','repos'].map(f=>load(`data/${f}.json.gz`).catch(()=>null))]);
    story=Math.max(0,NAMES.indexOf(location.hash.slice(1)));mark();
    META.reports=META.reports.filter(r=>r.end);META.last=META.reports.filter(r=>r.days=='30').map(r=>r.end).sort().pop();
    META.first=META.reports.map(r=>addDays(r.end,1-r.days)).sort()[0];META.targeting??=[];
    HEALTH.last=Object.values(HEALTH.files).flatMap(f=>Object.values(f).map(x=>x.last||'')).sort().pop();
    const years=[];for(let y=+META.first.slice(0,4);y<=+META.last.slice(0,4);y++)years.push(y);
    Ribbon.init({first:META.first,last:META.last,change:setPeriod,years:Promise.all(years.map(y=>get(`data/d/${y}.json.gz`).catch(()=>null))),country:()=>sel>=0?D.countries[sel]:null});paint();
    u=new URLSearchParams(location.search);const ok=x=>/^\d{4}-\d\d-\d\d$/.test(x||'')&&!isNaN(Date.parse(x)),n=clamp(+u.get('days')||30,1,3650);sel=PLACES.findIndex(c=>c.cc==u.get('country')?.toUpperCase());
    await Promise.race([Promise.all(['600 13px "Schibsted Grotesk"','600 100px "Bodoni Moda"'].map(f=>document.fonts?.load(f))),new Promise(r=>setTimeout(r,900))]).catch(()=>{});   // label widths decide where the clusters fit
    await setPeriod(ok(u.get('from'))&&ok(u.get('to'))?u.get('from'):addDays(META.last,1-n),ok(u.get('from'))&&ok(u.get('to'))?u.get('to'):META.last,false);
    requestAnimationFrame(frame);let size0=[W,H];new ResizeObserver(()=>{const b=stage.getBoundingClientRect();if(Math.abs(b.width-size0[0])>1||Math.abs(b.height-size0[1])>1){size0=[b.width,b.height];layout()}}).observe(stage);
    document.fonts?.ready.then(()=>{for(const e of labels.children)e._w=undefined;measure()});
  }catch(e){console.error(e);steps.innerHTML='<section class="step on"><div><h2>The archive did not load</h2><p class="sub"></p></div></section>';steps.querySelector('.sub').textContent=`${e.message}. Reload the page to try again.`}
})();
}
