// The strip in the date drawer: spend per day, with a window that can be dragged to any period.
const Ribbon=(()=>{
const {addDays,between}=Period,$=s=>document.querySelector(s);
const root=$('#time'),cv=$('#days'),win=$('#win'),hl=$('#hl'),hr=$('#hr'),from=$('#from'),to=$('#to'),msg=$('#timemsg');
let o,a='',b='',n=0,world=null,byCountry=null,W=0,H=0;
const x=d=>between(o.first,d)/n*W,day=px=>addDays(o.first,Math.max(0,Math.min(n-1,Math.floor(px/W*n))));
const long=d=>new Date(d+'T12:00').toLocaleDateString('en-GB',{day:'numeric',month:'long',year:'numeric'});
const PRESETS=[[7,'7 days'],[30,'30 days'],[90,'90 days'],[365,'1 year'],[0,'All']];
function init(opt){
  o=opt;n=between(o.first,o.last)+1;for(const e of[from,to]){e.min=o.first;e.max=o.last}
  $('#presets').innerHTML=PRESETS.filter(p=>!p[0]||p[0]<n).map(p=>`<button data-n="${p[0]}">${p[1]}</button>`).join('');
  o.years.then(ys=>{world=new Float64Array(n);byCountry={};
    for(const y of ys)if(y)for(const cc in y.usd){const l=byCountry[cc]??=new Float64Array(n);y.days.forEach((d,i)=>{const k=between(o.first,d),v=+y.usd[cc][i]||0;if(k>=0&&k<n){l[k]+=v;world[k]+=v}})}draw()});
  new ResizeObserver(draw).observe(cv.parentElement);draw();
}
function draw(){
  if(!a)return;const r=cv.parentElement.getBoundingClientRect(),q=Math.min(devicePixelRatio||1,2);W=r.width;H=r.height;if(!W)return;
  cv.width=W*q;cv.height=H*q;const c=cv.getContext('2d'),css=getComputedStyle(cv);c.scale(q,q);
  const sel=o.country(),v=sel?byCountry?.[sel.cc]:world,ink=css.color,soft=getComputedStyle($('#ribbonname')).color,base=H-19,step=W/n;
  $('#ribbonname').textContent=`${sel?sel.name:'World'}, spend per day`;
  // months or years, as many as fit
  c.font='12px "Schibsted Grotesk",system-ui,sans-serif';c.fillStyle=soft;let free=-99;const perMonth=30.4*step;
  for(let d=o.first.slice(0,8)+'01';d<=o.last;d=addDays(d.slice(0,8)+'28',5).slice(0,8)+'01'){if(d<o.first)continue;const m=+d.slice(5,7);if(perMonth<14&&(m-1)%3&&m!=1||perMonth<5&&m!=1)continue;
    const X=x(d),t=m==1||free<0?new Date(d+'T12:00').toLocaleDateString('en-GB',perMonth<14&&m==1?{year:'numeric'}:{month:'short',year:'numeric'}):new Date(d+'T12:00').toLocaleDateString('en-GB',{month:'short'}),w=c.measureText(t).width;
    c.fillRect(X,base,1,4);if(X>free&&X+w<W){c.fillText(t,X,H-3);free=X+w+10}}
  if(!v){place();return}
  // one bar per day, or the mean of the days that share a bar
  const w=Math.max(step,2.5),k=Math.ceil(W/w),bars=[];for(let i=0;i<k;i++){const p=Math.floor(i*w/step),e=Math.max(p+1,Math.floor((i+1)*w/step));let s=0,m=0;for(let j=p;j<e&&j<n;j++)if(world[j]>0){s+=v[j];m++}bars.push([i*w,m?s/m:0,addDays(o.first,Math.min(n-1,p))])}
  const max=Math.max(...bars.map(q=>q[1]),1);
  for(const[X,s,d]of bars){if(!s)continue;const h=Math.max(1,s/max*(base-8));c.globalAlpha=d>=a&&d<=b?1:.32;c.fillStyle=ink;c.fillRect(X,base-h,Math.max(1,w*.62),h)}
  c.globalAlpha=1;place();
}
function place(){
  const l=x(a),r=x(addDays(b,1));win.style.left=l+'px';win.style.width=Math.max(2,r-l)+'px';
  // short periods get grips outside the window, so there is always something to hold
  root.classList.toggle('narrow',r-l<48);from.value=a;to.value=b;
  for(const[e,d,t]of[[hl,a,'First day'],[hr,b,'Last day']]){e.setAttribute('aria-valuemin',0);e.setAttribute('aria-valuemax',n-1);e.setAttribute('aria-valuenow',between(o.first,d));e.setAttribute('aria-valuetext',long(d));e.setAttribute('aria-label',t)}
  const len=between(a,b)+1;$('#len').textContent=`${len} day${len>1?'s':''}`;
  document.querySelectorAll('#presets button').forEach(e=>e.setAttribute('aria-pressed',+e.dataset.n?len==+e.dataset.n&&b==o.last:len==n));
}
function set(f,t){a=f;b=t;draw()}
const apply=()=>{say('');o.change(a,b)};
const shift=(k)=>{const len=between(a,b);let f=addDays(a,k);if(f<o.first)f=o.first;let t=addDays(f,len);if(t>o.last){t=o.last;f=addDays(t,-len)}if(f<o.first)f=o.first;set(f,t)};
// dragging
let drag=null;
const down=(e,kind)=>{if(e.button)return;e.preventDefault();e.stopPropagation();cv.parentElement.setPointerCapture(e.pointerId);drag={kind,x:e.clientX,a,b,moved:false};(kind=='l'?hl:kind=='r'?hr:win).focus({preventScroll:true})};
hl.addEventListener('pointerdown',e=>down(e,'l'));hr.addEventListener('pointerdown',e=>down(e,'r'));win.addEventListener('pointerdown',e=>down(e,'m'));
cv.addEventListener('pointerdown',e=>{if(e.button)return;const d=day(e.clientX-cv.getBoundingClientRect().left),len=between(a,b);set(a,b);const mid=addDays(d,-Math.floor(len/2));shift(between(a,mid));down(e,'m');drag.moved=true});
cv.parentElement.addEventListener('pointermove',e=>{if(!drag)return;const k=Math.round((e.clientX-drag.x)/W*n);if(k)drag.moved=true;
  if(drag.kind=='m'){a=drag.a;b=drag.b;shift(k);return}
  const p=addDays(drag.kind=='l'?drag.a:drag.b,k),q=p<o.first?o.first:p>o.last?o.last:p;drag.kind=='l'?set(q>b?b:q,b):set(a,q<a?a:q)});
const end=e=>{if(!drag)return;const d=drag;drag=null;if(e.type=='pointercancel'){set(d.a,d.b);return}if(d.moved)apply()};
cv.parentElement.addEventListener('pointerup',end);cv.parentElement.addEventListener('pointercancel',end);
// keyboard: arrows move a day, with Shift a week
let wait=0;const later=()=>{clearTimeout(wait);wait=setTimeout(apply,350)};
root.addEventListener('keydown',e=>{const k={ArrowLeft:-1,ArrowRight:1,ArrowDown:-1,ArrowUp:1}[e.key];if(!k||![hl,hr,win].includes(e.target))return;e.preventDefault();const s=k*(e.shiftKey?7:1);
  if(e.target==win)shift(s);else{const l=e.target==hl,q=addDays(l?a:b,s);if(q>=o.first&&q<=o.last&&(l?q<=b:q>=a))l?set(q,b):set(a,q)}later()});
for(const e of[from,to])e.addEventListener('change',()=>{const f=from.value,t=to.value;if(!f||!t){place();return}if(f<o.first||t>o.last||f>t){say(f>t?'The first day has to come before the last day.':`The archive runs from ${long(o.first)} to ${long(o.last)}.`);return}a=f;b=t;apply()});
$('#presets').addEventListener('click',e=>{const k=e.target.closest('button')?.dataset.n;if(k===undefined)return;a=+k?addDays(o.last,1-k):o.first;b=o.last;apply()});
const say=t=>{msg.textContent=t;msg.hidden=!t};
const busy=(i,all)=>{const h=$('header');h.style.setProperty('--load',all?i/all:1);h.classList.toggle('busy',i<all);$('main').setAttribute('aria-busy',i<all)};
return{init,set,draw,busy,say,done:()=>{}};
})();
