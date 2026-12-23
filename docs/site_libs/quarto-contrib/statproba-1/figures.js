/* Figures à manipuler. Chaque figure est une fonction de FIG ; elle dépend de lois.js. */
(function(){
const {LOIS,quantile,Phi,qnorm}=Lois,C={encre:'#26120A',orange:'#D9641C',pale:'#FBD3B5',bleu:'#1B3CB4',bleupale:'#C9D3F6',grille:'#F1E2D7',axe:'#8C7467'};
const doux=matchMedia('(prefers-reduced-motion: reduce)').matches;
const nb=(x,d=2)=>!isFinite(x)?(Number.isNaN(x)?'non définie':x>0?'infinie':'−∞'):(Math.abs(x)<.5*10**-d?0:x).toFixed(d).replace('.',',').replace('-','−');
const alea=g=>()=>{g=g+0x6D2B79F5|0;let t=Math.imul(g^g>>>15,1|g);t=t+Math.imul(t^t>>>7,61|t)^t;return((t^t>>>14)>>>0)/4294967296;};
const gauss=r=>Math.sqrt(-2*Math.log(1-r()))*Math.cos(2*Math.PI*r());
let num=0;
const curs=(n,lab,a,b,p,v)=>{const id='c'+(++num);return `<label for="${id}">${lab} <input id="${id}" type="range" name="${n}" min="${a}" max="${b}" step="${p}" value="${v}"><output for="${id}"></output></label>`;};
const choix=(n,lab,o)=>{const id='c'+(++num);return `<label for="${id}">${lab} <select id="${id}" name="${n}">${o.map(([v,t])=>`<option value="${v}">${t}</option>`).join('')}</select></label>`;};
const bouton=(n,t)=>`<button type="button" name="${n}">${t}</button>`;
function cadre(el,aria,regl){el.innerHTML=`<canvas role="img" aria-label="${aria}"></canvas><div class="regl">${regl}</div><p class="lecture" aria-live="polite"></p>`;
 const q=s=>el.querySelector(s);return{el,q,cv:q('canvas'),dire:h=>{q('.lecture').innerHTML=h;},v:n=>+q(`[name=${n}]`).value,s:n=>q(`[name=${n}]`).value};}
function plan(cv,ratio){const g=cv.getContext('2d'),P={g};
 P.prep=(x0,x1,y0,y1,mg=[14,18,34,18])=>{const w=cv.clientWidth,h=Math.max(270,Math.min(470,Math.round(w*ratio))),k=devicePixelRatio||1;cv.width=w*k;cv.height=h*k;cv.style.height=h+'px';g.setTransform(k,0,0,k,0,0);g.clearRect(0,0,w,h);
  Object.assign(P,{w,h,x0,x1,y0,y1,g0:mg[3],d0:w-mg[1],b0:h-mg[2],h0:mg[0]});P.X=x=>P.g0+(x-P.x0)/(P.x1-P.x0)*(P.d0-P.g0);P.Y=y=>P.b0-(y-P.y0)/(P.y1-P.y0)*(P.b0-P.h0);P.ix=p=>P.x0+(p-P.g0)/(P.d0-P.g0)*(P.x1-P.x0);P.iy=p=>P.y0+(P.b0-p)/(P.b0-P.h0)*(P.y1-P.y0);};
 P.ligne=(a,b,c,d,col,l=1,t=[])=>{g.beginPath();g.moveTo(P.X(a),P.Y(b));g.lineTo(P.X(c),P.Y(d));g.strokeStyle=col;g.lineWidth=l;g.setLineDash(t);g.stroke();g.setLineDash([]);};
 P.courbe=(f,a,b,col,l=2.5)=>{g.save();g.beginPath();g.rect(P.g0,0,P.d0-P.g0,P.b0+2);g.clip();g.beginPath();for(let i=0;i<=500;i++){const x=a+(b-a)*i/500,y=P.Y(f(x));i?g.lineTo(P.X(x),y):g.moveTo(P.X(x),y);}g.strokeStyle=col;g.lineWidth=l;g.stroke();g.restore();};
 P.aire=(f,a,b,col)=>{if(b<=a)return;g.save();g.beginPath();g.rect(P.g0,0,P.d0-P.g0,P.b0+2);g.clip();g.beginPath();g.moveTo(P.X(a),P.Y(0));for(let i=0;i<=300;i++){const x=a+(b-a)*i/300;g.lineTo(P.X(x),P.Y(Math.min(f(x),P.y1*3)));}g.lineTo(P.X(b),P.Y(0));g.fillStyle=col;g.fill();g.restore();};
 P.barre=(a,b,y,col)=>{g.fillStyle=col;const u=P.X(a),v=P.X(b);g.fillRect(u,P.Y(y),Math.max(1,v-u),P.Y(0)-P.Y(y));};
 P.point=(x,y,col,r=4,vide)=>{g.beginPath();g.arc(P.X(x),P.Y(y),r,0,7);g.fillStyle=vide?'#fff':col;g.fill();if(vide){g.strokeStyle=col;g.lineWidth=1.5;g.stroke();}};
 P.texte=(s,x,y,col=C.encre,al='left',t=14)=>{g.font=`600 ${t}px Archivo,sans-serif`;g.textAlign=al;g.lineJoin='round';g.lineWidth=4;g.strokeStyle='#fff';g.strokeText(s,x,y);g.fillStyle=col;g.fillText(s,x,y);};
 P.axe=(fmt=x=>nb(x,0),n=6)=>{const e=(P.x1-P.x0)/n,m=10**Math.floor(Math.log10(e)),p=[1,2,5,10].map(k=>k*m).find(k=>k>=e*.99);P.ligne(P.x0,P.y0,P.x1,P.y0,C.encre,1.5);
  for(let x=Math.ceil(P.x0/p-1e-9)*p;x<=P.x1+1e-9;x+=p){const X=P.X(x);g.strokeStyle=C.encre;g.lineWidth=1;g.beginPath();g.moveTo(X,P.b0);g.lineTo(X,P.b0+5);g.stroke();P.texte(p<1?nb(x,Math.ceil(-Math.log10(p)-1e-9)):fmt(x),X,P.b0+20,C.axe,'center',13);}};
 return P;}
function lancer(o,dessin){const maj=()=>{o.el.querySelectorAll('label').forEach(l=>{const i=l.querySelector('input'),u=l.querySelector('output');if(i&&u)u.textContent=nb(+i.value,(i.step.split('.')[1]||'').length);});if(o.cv.clientWidth)dessin();};
 o.el.addEventListener('input',maj);new ResizeObserver(maj).observe(o.el);if(document.fonts)document.fonts.ready.then(maj);maj();return maj;}
const NORMALE=(m,s)=>x=>LOIS.normale.f(x,{m,s});

const FIG={
galton(el){const o=cadre(el,'Billes qui traversent une planche de Galton et s’empilent dans les cases.',curs('n','rangées n',2,20,1,10)+curs('p','p',.1,.9,.05,.5)+bouton('go','Lâcher 200 billes')+bouton('z','Vider'));
 const P=plan(o.cv,.62);let cases=[],billes=[],total=0,cle='',r=alea(7),id=0;
 const lacher=k=>{const n=o.v('n'),p=o.v('p');for(let i=0;i<k;i++){const t=[];for(let j=0;j<n;j++)t.push(r()<p?1:0);billes.push({t,d:i*(doux?0:1.3)});}};
 const poser=b=>{const k=b.t.reduce((a,c)=>a+c,0);cases[k]++;total++;};
 const dessin=()=>{const n=o.v('n'),p=o.v('p');if(cle!==n+'/'+p){cle=n+'/'+p;cases=Array(n+1).fill(0);total=0;billes=[];lacher(300);billes.forEach(poser);billes=[];}
  const loi={n,p},mx=Math.max(...Array.from({length:n+1},(_,k)=>LOIS.binomiale.f(k,loi)));
  P.prep(-1,n+1,0,mx*1.25*2.1,[10,16,34,16]);const ht=P.Y(mx*1.25),pas=(ht-24)/n;
  for(let j=0;j<n;j++)for(let i=0;i<=j;i++){P.g.beginPath();P.g.arc(P.X(n/2+i-j/2),16+j*pas,2.4,0,7);P.g.fillStyle=C.axe;P.g.fill();}
  cases.forEach((c,k)=>P.barre(k-.42,k+.42,total?c/total:0,C.pale));
  for(let k=0;k<=n;k++){const y=LOIS.binomiale.f(k,loi);P.ligne(k-.42,y,k+.42,y,C.bleu,3);}
  P.courbe(NORMALE(n*p,Math.sqrt(n*p*(1-p))),-1,n+1,C.orange,2);P.axe(x=>nb(x,0),Math.min(n+1,10));
  billes.forEach(b=>{if(b.d>0)return;const s=-b.d/5,j=Math.min(n,Math.floor(s)),f=s-j,a=b.t.slice(0,j).reduce((x,c)=>x+c,0),x=n/2+a-j/2+(j<n?(b.t[j]-.5)*f:0),y=j<n?16+(j+f)*pas-Math.sin(f*Math.PI)*pas*.25:Math.min(P.b0-4,16+n*pas+(s-n)*22);P.g.beginPath();P.g.arc(P.X(x),y,3.6,0,7);P.g.fillStyle=C.orange;P.g.fill();});
  o.dire(`${total} billes tombées. Barres : fréquences observées. Traits bleus : loi binomiale. Courbe orange : loi normale d’espérance np = <strong>${nb(n*p,1)}</strong> et d’écart-type <strong>${nb(Math.sqrt(n*p*(1-p)))}</strong>.${n*Math.min(p,1-p)<5?' Ici np ou n(1−p) est inférieur à 5 : l’approximation normale est médiocre.':''}`);};
 const maj=lancer(o,dessin);
 const boucle=()=>{billes.forEach(b=>b.d-=1);const n=o.v('n');billes=billes.filter(b=>{if(-b.d/5>n+4){poser(b);return false;}return true;});dessin();id=billes.length?requestAnimationFrame(boucle):0;};
 o.q('[name=go]').addEventListener('click',()=>{const debut=billes.length;lacher(200);if(doux){billes.forEach(poser);billes=[];return maj();}if(!debut&&!id)id=requestAnimationFrame(boucle);});
 o.q('[name=z]').addEventListener('click',()=>{billes=[];cases.fill(0);total=0;maj();});},
grandsnombres(el){const o=cadre(el,'Fréquence des succès en fonction du nombre d’épreuves, pour plusieurs suites.',curs('p','p',.05,.95,.05,.5)+curs('e','ε',.01,.2,.01,.05)+bouton('go','Nouvelles suites'));
 const P=plan(o.cv,.48);let g=3;const N=5000;const maj=lancer(o,()=>{const p=o.v('p'),e=o.v('e');P.prep(0,Math.log10(N),Math.max(0,p-.42),Math.min(1,p+.42));
  P.g.fillStyle=C.bleupale;P.g.fillRect(P.g0,P.Y(Math.min(P.y1,p+e)),P.d0-P.g0,P.Y(Math.max(P.y0,p-e))-P.Y(Math.min(P.y1,p+e)));P.ligne(P.x0,p,P.x1,p,C.bleu,2);
  let dehors=0;P.g.save();P.g.beginPath();P.g.rect(P.g0,P.h0,P.d0-P.g0,P.b0-P.h0);P.g.clip();
  for(let s=0;s<12;s++){const r=alea(g*100+s);let k=0;P.g.beginPath();for(let n=1;n<=N;n++){k+=r()<p;const X=P.X(Math.log10(n)),Y=P.Y(k/n);n>1?P.g.lineTo(X,Y):P.g.moveTo(X,Y);}if(Math.abs(k/N-p)>=e)dehors++;P.g.strokeStyle=s?'rgba(38,18,10,.35)':C.orange;P.g.lineWidth=s?1:2.4;P.g.stroke();}P.g.restore();
  P.ligne(P.x0,P.y0,P.x1,P.y0,C.encre,1.5);[1,10,100,1000,5000].forEach(n=>P.texte(n.toLocaleString('fr-FR'),P.X(Math.log10(n)),P.b0+20,C.axe,n===1?'left':n===5000?'right':'center',13));P.texte('p',P.g0+4,P.Y(p)-6,C.bleu);
  const T=p*(1-p)/(N*e*e);o.dire(`Douze suites de 5 000 épreuves, échelle logarithmique. À la fin, <strong>${dehors}</strong> suite${dehors>1?'s sont':' est'} hors de la bande de largeur 2ε. Tchebychev borne cette probabilité par ${T>=1?'1 : il ne dit rien ici':nb(T,4)}. L’approximation normale la situe ${(q=>q<1e-4?'sous 0,0001':'à '+nb(q,4))(2*(1-Phi(e/Math.sqrt(p*(1-p)/N))))}.`);});
 o.q('[name=go]').addEventListener('click',()=>{g++;maj();});},
tcl(el){const S={exponentielle:['Exponentielle',u=>-Math.log(1-u),1,1],uniforme:['Uniforme',u=>u,.5,Math.sqrt(1/12)],piece:['Pile ou face, p = 0,1',u=>+(u<.1),.1,.3],pareto:['Pareto, α = 1,5 (variance infinie)',u=>(1-u)**(-1/1.5),3,null]};
 const o=cadre(el,'Histogramme de moyennes d’échantillons comparé à la loi normale.',choix('s','Loi des données',Object.entries(S).map(([k,v])=>[k,v[0]]))+curs('n','n',1,100,1,5)+bouton('go','Retirer'));
 const P=plan(o.cv,.5);let g=1;const R=4000;const maj=lancer(o,()=>{const[,f,m,s]=S[o.s('s')],n=o.v('n'),r=alea(g*977),z=[];for(let i=0;i<R;i++){let t=0;for(let j=0;j<n;j++)t+=f(r());z.push(t/n);}
  let e=s?s/Math.sqrt(n):0;if(!s){const t=[...z].sort((a,b)=>a-b);e=(t[Math.floor(.75*R)]-t[Math.floor(.25*R)])/1.349;}
  const pas=o.s('s')==='piece'?Math.max(.25,Math.ceil(.25/(1/(n*e)))/(n*e)):.25,h={};let hors=0;z.forEach(x=>{const u=(x-m)/e;if(Math.abs(u)>4.5)hors++;const k=o.s('s')==='piece'?Math.round(u/pas):Math.floor(u/pas);h[k]=(h[k]||0)+1;});
  P.prep(-4.5,4.5,0,Math.max(.46,Math.min(1.2,Math.max(...Object.values(h))/R/pas*1.05)));const dec=o.s('s')==='piece'?-.5:0;
  P.g.save();P.g.beginPath();P.g.rect(P.g0,0,P.d0-P.g0,P.b0);P.g.clip();Object.entries(h).forEach(([k,c])=>P.barre((+k+dec)*pas+.01,(+k+dec+1)*pas-.01,c/R/pas,C.pale));P.g.restore();
  P.courbe(NORMALE(0,1),-4.5,4.5,C.bleu);P.axe();
  o.dire(s?`4 000 moyennes de ${n} observations, centrées et réduites. ${n<5?'La forme des données se voit encore.':'L’histogramme se rapproche de la loi normale, en bleu.'} Augmentez n.`:`La variance est infinie : le théorème ne s’applique pas. On réduit ici par l’écart interquartile. <strong>${hors}</strong> moyennes sur 4 000 sortent du cadre ; une loi normale en donnerait presque toujours 0. Augmenter n ne règle rien.`);});
 o.q('[name=go]').addEventListener('click',()=>{g++;maj();});},
bayes(el){const o=cadre(el,'Mille transactions : fraudes et alertes.',curs('a','fraudes (%)',.5,30,.5,1)+curs('s','fraudes détectées (%)',50,100,1,90)+curs('f','fausses alertes (%)',0,30,.5,5));
 const P=plan(o.cv,.5);lancer(o,()=>{const a=o.v('a')/100,s=o.v('s')/100,f=o.v('f')/100;P.prep(0,1,0,1,[12,14,12,14]);const col=P.w>620?50:25,li=1000/col,dx=(P.w-28)/col,dy=(P.h-24)/li,ray=Math.min(dx,dy)*.38,F=Math.round(1000*a),A=Math.round(1000*a*s),B=Math.round(1000*(1-a)*f);
  for(let i=0;i<1000;i++){const x=14+(i%col+.5)*dx,y=12+(Math.floor(i/col)+.5)*dy,fr=i<F,al=fr?i<A:i-F<B;P.g.beginPath();P.g.arc(x,y,ray,0,7);P.g.fillStyle=fr?C.orange:'#EADDD3';P.g.fill();if(al){P.g.beginPath();P.g.arc(x,y,ray+1,0,7);P.g.strokeStyle=C.bleu;P.g.lineWidth=2.5;P.g.stroke();}}
  const d=a*s+(1-a)*f;o.dire(`Points orange : fraudes. Cercles bleus : alertes. Sur 1 000 transactions, environ ${A} fraude${A>1?'s':''} signalée${A>1?'s':''} et ${B} fausse${B>1?'s':''} alerte${B>1?'s':''}. ${d>0?`Probabilité qu’une transaction signalée soit une fraude : <strong>${nb(100*a*s/d,1)} %</strong>.`:''}`);});},
vraisemblance(el){const o=cadre(el,'Courbe de vraisemblance d’une proportion, avec son maximum.',curs('n','épreuves n',5,200,1,10)+curs('t','part de succès (%)',0,100,5,70)+curs('p','p essayé',.01,.99,.01,.4));
 const P=plan(o.cv,.48);lancer(o,()=>{const n=o.v('n'),s=Math.round(n*o.v('t')/100),h=s/n,p=o.v('p'),l=x=>(s?s*Math.log(x):0)+(n-s?(n-s)*Math.log(1-x):0),M=l(h),f=x=>x<=0?(s?0:1):x>=1?(n-s?0:1):Math.exp(l(x)-M);P.prep(0,1,0,1.12);
  P.aire(f,0,1,C.pale);P.courbe(f,0,1,C.orange);P.ligne(h,0,h,1,C.encre,1.5,[5,4]);P.ligne(p,0,p,f(p),C.bleu,2);P.point(p,f(p),C.bleu,6);P.axe(x=>nb(x,1),10);P.texte('p̂',P.X(h)+(h>.9?-20:6),P.Y(1.03),C.encre);
  const r=f(p);o.dire(`${s} succès sur ${n}. Le maximum est en p̂ = <strong>${nb(h,3)}</strong>, d’erreur standard estimée ${nb(Math.sqrt(h*(1-h)/n),4)}. La valeur p = ${nb(p)} rend les données ${r<1e-6?'plus d’un million de fois':nb(1/r,r>.1?2:0)+' fois'} moins probables que p̂.`);});},
confiance(el){const o=cadre(el,'Cent intervalles de confiance et la vraie moyenne.',curs('c','niveau (%)',50,99,1,95)+curs('n','n',4,100,1,25)+bouton('go','100 nouveaux échantillons'));
 const P=plan(o.cv,.62);let g=1,tot=0,ok=0,cle='';const maj=lancer(o,()=>{const c=o.v('c')/100,n=o.v('n'),z=qnorm(.5+c/2),e=10/Math.sqrt(n),r=alea(g*31),k=c+'/'+n;P.prep(50-16,50+16,0,101);P.ligne(50,0,50,101,C.encre,1.5);let m=0;
  for(let i=1;i<=100;i++){const x=50+e*gauss(r),a=x-z*e,b=x+z*e,d=a<=50&&b>=50;m+=d;P.ligne(a,i,b,i,d?C.bleu:C.orange,d?1.5:3);P.point(x,i,d?C.bleu:C.orange,1.8);}
  if(cle!==k+'/'+g){if(!cle.startsWith(k+'/')){tot=0;ok=0;}tot+=100;ok+=m;cle=k+'/'+g;}P.axe();P.texte('μ = 50',P.X(50)+6,P.h0+10);
  o.dire(`<strong>${m}</strong> intervalles sur 100 contiennent μ ; les autres sont en orange. Depuis le début avec ces réglages : ${ok} sur ${tot}, soit ${nb(100*ok/tot,1)} %. Écart-type des données : 10. Demi-largeur : ${nb(z*e)}.`);});
 o.q('[name=go]').addEventListener('click',()=>{g++;maj();});},
puissance(el){const o=cadre(el,'Lois de la moyenne sous H0 et sous H1, avec le seuil de rejet.',curs('d','effet μ₁ − μ₀',0,12,.5,5)+curs('n','n',4,100,1,25)+curs('a','α (%)',1,20,1,5));
 const P=plan(o.cv,.48);lancer(o,()=>{const d=o.v('d'),n=o.v('n'),a=o.v('a')/100,s=10/Math.sqrt(n),z=qnorm(1-a),c=50+z*s,f0=NORMALE(50,s),f1=NORMALE(50+d,s),mx=f0(50),x0=50-3.6*s,x1=50+d+3.6*s;P.prep(x0,x1,0,mx*1.22);
  P.aire(f1,c,x1,C.bleupale);P.aire(f0,c,x1,C.orange);P.courbe(f0,x0,x1,C.encre,2);P.courbe(f1,x0,x1,C.bleu,2.5);P.ligne(c,0,c,mx*1.12,C.encre,1.5,[5,4]);P.axe();P.texte('H₀',P.X(50)-(d<1.5*s?26:8),P.Y(mx)-7);if(d)P.texte('H₁',P.X(50+d)+(d<1.5*s?8:-8),P.Y(mx)-7,C.bleu);P.texte('seuil c',P.X(c)+5,P.h0+8,C.encre);
  const w=Phi(d/s-z);o.dire(`On rejette H₀ au-delà de c = ${nb(c)}. Surface orange : α = ${nb(100*a,0)} %. Surface bleue : puissance = <strong>${nb(100*w,1)} %</strong>. ${d?`Pour atteindre 80 % avec cet effet, il faut n = ${Math.ceil(((z+qnorm(.8))*10/d)**2)}.`:'Sans effet, la puissance est égale à α.'}`);});},
moindrescarres(el){const depart=[[1,2],[2,3],[3,7],[4.5,6],[6,8.5],[7.5,8],[9,12]];let pts=depart.map(p=>[...p]),pris=-1;
 const o=cadre(el,'Nuage de points, droite des moindres carrés et carrés des résidus. Les points se déplacent à la souris ou au doigt.',bouton('trois','Les trois points du calcul')+bouton('z','Remettre')+bouton('ab','Ajouter un point aberrant'));
 const P=plan(o.cv,.58);const maj=lancer(o,()=>{const u=o.cv.clientWidth;P.prep(0,11,0,14);const n=pts.length,mx=pts.reduce((a,p)=>a+p[0],0)/n,my=pts.reduce((a,p)=>a+p[1],0)/n;let xy=0,xx=0,yy=0;pts.forEach(([x,y])=>{xy+=(x-mx)*(y-my);xx+=(x-mx)**2;yy+=(y-my)**2;});P.axe();P.ligne(0,0,0,14,C.encre,1.5);
  if(xx<1e-9){pts.forEach(p=>P.point(...p,C.orange,7));return o.dire('Tous les x sont égaux : la pente n’est pas définie.');}const b=xy/xx,a=my-b*mx;let S=0;
  P.g.save();P.g.beginPath();P.g.rect(P.g0,P.h0,P.d0-P.g0,P.b0-P.h0);P.g.clip();pts.forEach(([x,y])=>{const f=a+b*x,c=Math.abs(P.Y(y)-P.Y(f)),X=P.X(x);S+=(y-f)**2;P.g.fillStyle='rgba(217,100,28,.2)';P.g.strokeStyle=C.orange;P.g.lineWidth=1;const g=X+c>P.d0?X-c:X;P.g.fillRect(g,Math.min(P.Y(y),P.Y(f)),c,c);P.g.strokeRect(g,Math.min(P.Y(y),P.Y(f)),c,c);});P.ligne(0,a,11,a+11*b,C.bleu,2.8);P.g.restore();
  P.point(mx,my,C.bleu,5,true);pts.forEach(p=>P.point(...p,C.encre,6.5));o.dire(`Droite : ŷ = ${nb(a)} ${b<0?'−':'+'} ${nb(Math.abs(b))} x. Somme des carrés des résidus : <strong>${nb(S)}</strong>.${yy>1e-9?` R² = <strong>${nb(1-S/yy,4)}</strong>.`:''} La droite passe toujours par le point moyen, le cercle bleu.`);});
 const ou=e=>{const r=o.cv.getBoundingClientRect();return[e.clientX-r.left,e.clientY-r.top];};
 o.cv.style.touchAction='none';o.cv.addEventListener('pointerdown',e=>{const[x,y]=ou(e);let m=30;pts.forEach((p,i)=>{const d=Math.hypot(P.X(p[0])-x,P.Y(p[1])-y);if(d<m){m=d;pris=i;}});if(pris>=0)o.cv.setPointerCapture(e.pointerId);});
 o.cv.addEventListener('pointermove',e=>{const[x,y]=ou(e);if(pris<0){o.cv.style.cursor=pts.some(p=>Math.hypot(P.X(p[0])-x,P.Y(p[1])-y)<20)?'grab':'default';return;}pts[pris]=[Math.min(10.8,Math.max(.2,P.ix(x))),Math.min(13.8,Math.max(.2,P.iy(y)))];maj();});['pointerup','pointercancel'].forEach(t=>o.cv.addEventListener(t,()=>pris=-1));
 o.q('[name=trois]').addEventListener('click',()=>{pts=[[1,2],[2,3],[3,7]];maj();});o.q('[name=z]').addEventListener('click',()=>{pts=depart.map(p=>[...p]);maj();});o.q('[name=ab]').addEventListener('click',()=>{pts.push([10,1+pts.length%3]);maj();});},
surapprentissage(el){const o=cadre(el,'Polynôme ajusté à douze points, et erreur sur de nouvelles données.',curs('d','degré',0,11,1,3)+curs('s','bruit σ',.05,.6,.05,.25)+bouton('go','Nouvelles données'));
 const P=plan(o.cv,.5),v=x=>Math.sin(2.6*x)+.4*x;let g=4;
 /* moindres carrés par QR (Gram-Schmidt répété) sur la base de Tchebychev */
 const base=(x,d)=>{const t=[1,x];for(let k=2;k<=d;k++)t.push(2*x*t[k-1]-t[k-2]);return t.slice(0,d+1);};
 const ajuster=(X,Y,d)=>{const A=X.map(x=>base(x,d)),Q=[],R=[];for(let j=0;j<=d;j++){let q=A.map(l=>l[j]);R.push(Array(d+1).fill(0));for(let t=0;t<2;t++)for(let i=0;i<j;i++){const c=q.reduce((s,a,k)=>s+a*Q[i][k],0);R[i][j]+=c;q=q.map((a,k)=>a-c*Q[i][k]);}const m=Math.hypot(...q);R[j][j]=m;Q.push(q.map(a=>a/m));}
  const c=Q.map(q=>q.reduce((s,a,k)=>s+a*Y[k],0));for(let i=d;i>=0;i--){for(let j=i+1;j<=d;j++)c[i]-=R[i][j]*c[j];c[i]/=R[i][i];}return x=>base(x,d).reduce((s,t,i)=>s+t*c[i],0);};
 const maj=lancer(o,()=>{const d=o.v('d'),s=o.v('s'),r=alea(g*53),X=Array.from({length:12},(_,i)=>-1+2*i/11),Y=X.map(x=>v(x)+s*gauss(r)),tx=Array.from({length:400},()=>-1+2*r()),ty=tx.map(x=>v(x)+s*gauss(r)),err=k=>{const f=ajuster(X,Y,k),m=(a,b)=>a.reduce((t,x,i)=>t+(f(x)-b[i])**2,0)/a.length;return[m(X,Y),m(tx,ty),f];};
  P.prep(-1.05,1.05,-2,2);const[ea,et,f]=err(d);let best=0,bv=1/0;for(let k=0;k<12;k++){const e=err(k)[1];if(e<bv){bv=e;best=k;}}
  for(let i=0;i<120;i++)if(Math.abs(ty[i])<2)P.point(tx[i],ty[i],'#DCC8BA',2.2);P.courbe(v,-1,1,C.axe,1.5);P.g.save();P.g.beginPath();P.g.rect(P.g0,P.h0,P.d0-P.g0,P.b0-P.h0);P.g.clip();P.courbe(f,-1,1,C.bleu,2.6);P.g.restore();X.forEach((x,i)=>P.point(x,Y[i],C.orange,6));P.axe(x=>nb(x,1),4);
  o.dire(`Degré ${d}. Erreur quadratique moyenne sur les 12 points : <strong>${nb(ea,3)}</strong>. Sur 400 nouvelles données : <strong>${nb(et,3)}</strong>. ${d===best?'C’est ici le meilleur degré pour prévoir.':d>best?`Le modèle suit le bruit : le degré ${best} prévoit mieux.`:`Le modèle est trop rigide : le degré ${best} prévoit mieux.`}`);});
 o.q('[name=go]').addEventListener('click',()=>{g++;maj();});},
loi(el){let cle='normale';const o=cadre(el,'Densité ou probabilités de la loi choisie.',choix('l','Loi',Object.entries(LOIS).map(([k,l])=>[k,l.nom]))+'<span class="par" style="display:contents"></span>'+curs('u','P(X ≤ x)',.001,.999,.001,.95)),P=plan(o.cv,.46);let maj;
 const poser=k=>{cle=k;o.q('select').value=k;o.q('.par').innerHTML=LOIS[k].par.map(p=>curs('p_'+p.k,p.lab,p.min,p.max,p.pas,p.v)).join('');if(maj)maj();};poser(cle);
 maj=lancer(o,()=>{if(o.s('l')!==cle)return poser(o.s('l'));const l=LOIS[cle],q={};l.par.forEach(p=>q[p.k]=o.v('p_'+p.k));if(cle==='hypergeometrique'){q.K=Math.min(q.K,q.N);q.n=Math.min(q.n,q.N);}
  const u=o.v('u'),x=quantile(l,u,q),s=l.supp(q);let a=isFinite(s[0])?s[0]:quantile(l,.002,q),b=isFinite(s[1])?s[1]:quantile(l,cle==='pareto'?.97:.995,q);const e=(b-a)*.04;
  if(l.d){b=Math.max(b,x);let m=0;for(let k=a;k<=b;k++)m=Math.max(m,l.f(k,q));P.prep(a-.7,b+.7,0,m*1.1);for(let k=a;k<=b;k++)P.barre(k-.38,k+.38,l.f(k,q),k<=x?C.bleu:C.pale);P.axe(x=>nb(x,0),Math.min(10,b-a+1.4));}
  else{b=Math.max(b,Math.min(x*1.05+e,a+(b-a)*2.5));let m=0;for(let i=1;i<400;i++)m=Math.max(m,l.f(a+(b-a)*i/400,q));const med=l.f(quantile(l,.5,q),q);P.prep(a-e,b+e,0,Math.min(m,med*7)*1.1);P.aire(y=>l.f(y,q),a+(isFinite(s[0])?(b-a)*1e-6:0),Math.min(x,b),C.bleupale);P.courbe(y=>l.f(y,q),isFinite(s[0])?a+(b-a)*1e-6:a-e,isFinite(s[1])?b-(b-a)*1e-6:b+e,C.bleu);if(x<=b+e)P.ligne(x,0,x,Math.min(P.y1,l.f(x,q)),C.orange,2.5);P.axe();}
  const M=l.m(q),V=l.v(q);o.dire(`${l.nom}. Espérance ${nb(M,3)}, variance ${nb(V,3)}. ${l.d?`Le quantile d’ordre ${nb(u,3)} est x = <strong>${x}</strong> et P(X ≤ ${x}) = ${nb(l.F(x,q),4)}.`:`P(X ≤ <strong>${nb(x,3)}</strong>) = ${nb(u,3)}.`}${x>b+e?' Ce quantile est à droite du cadre.':''}`);});
 document.querySelectorAll('.loi[data-loi]').forEach(d=>{const b=document.createElement('button');b.type='button';b.className='voir';b.textContent='Tracer cette loi';b.addEventListener('click',()=>{poser(d.dataset.loi);el.scrollIntoView({behavior:doux?'auto':'smooth',block:'center'});});d.append(b);});}
};
document.querySelectorAll('.figure-vive[data-figure]').forEach(e=>{const f=FIG[e.dataset.figure];if(f)f(e);});
/* petites densités de l'accueil, calculées avec les mêmes fonctions */
document.querySelectorAll('.mur-lois svg[data-loi]').forEach(s=>{const l=LOIS[s.dataset.loi],q={};l.par.forEach(p=>q[p.k]=p.v);const b=l.supp(q),d=l.d,x0=isFinite(b[0])?b[0]:quantile(l,.003,q),x1=isFinite(b[1])?b[1]:quantile(l,.985,q);let h='',m=0;
 if(d){const n=x1-x0+1;for(let k=x0;k<=x1;k++)m=Math.max(m,l.f(k,q));for(let k=x0;k<=x1;k++){const y=66*l.f(k,q)/m;h+=`<rect x="${(k-x0)*150/n+1}" y="${74-y}" width="${150/n-2}" height="${y}" fill="${C.orange}"/>`;}}
 else{const p=[];for(let i=0;i<=120;i++)p.push(l.f(x0+(x1-x0)*(i+(i?0:.01)-(i===120?.01:0))/120,q));m=Math.max(...p);h=`<path fill="${C.orange}" d="M0 74${p.map((y,i)=>`L${i*1.25} ${74-66*y/m}`).join('')}L150 74z"/>`;}
 s.setAttribute('viewBox','0 0 150 74');s.setAttribute('preserveAspectRatio','none');s.innerHTML=h;});
})();
