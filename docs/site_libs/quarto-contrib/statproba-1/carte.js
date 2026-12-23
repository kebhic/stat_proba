/* Carte des volumes : itinéraires, tracé, fiche ; filtre du catalogue. */
(function(){
document.querySelectorAll('.carte').forEach(carte=>{
 const zone=carte.parentElement,btns=[...zone.querySelectorAll('.itineraires button')],pts=[...carte.querySelectorAll('.pt')],svg=carte.querySelector('.trace'),trait=svg.querySelector('path'),
  texte=zone.querySelector('.itineraire-texte'),fiche=zone.querySelector('.fiche'),parId=Object.fromEntries(pts.map(p=>[p.dataset.id,p])),etroit=matchMedia('(max-width:860px)');
 let suite=[];
 const tracer=anime=>{const r=carte.getBoundingClientRect(),c=suite.map(id=>{const b=parId[id].querySelector('i').getBoundingClientRect();return[b.left+b.width/2-r.left,b.top+b.height/2-r.top];});
  svg.setAttribute('viewBox',`0 0 ${r.width} ${r.height}`);let d='';
  c.forEach(([x,y],i)=>{if(!i){d=`M${x} ${y}`;return;}const[u,v]=c[i-1],m=(x-u)/2;d+=Math.abs(x-u)<4?`C${u-34} ${v},${x-34} ${y},${x} ${y}`:`C${u+m} ${v},${x-m} ${y},${x} ${y}`;});
  trait.setAttribute('d',d||'M0 0');trait.classList.remove('anime');
  if(anime&&d){trait.style.setProperty('--l',Math.ceil(trait.getTotalLength()));void trait.getBoundingClientRect();trait.classList.add('anime');}};
 const choisir=(b,anime)=>{btns.forEach(x=>x.setAttribute('aria-pressed',x===b));suite=b.dataset.volumes.split(' ').filter(Boolean);texte.textContent=b.dataset.texte;
  carte.classList.toggle('choisi',suite.length>0);pts.forEach(p=>{const k=suite.indexOf(p.dataset.id);p.classList.toggle('sur',k>=0);p.querySelector('i').textContent=k>=0?k+1:'';});tracer(anime);};
 const lien=p=>{const a=document.createElement('a');a.href=p.href;a.textContent=p.querySelector('span').textContent;return a;};
 const voir=p=>{pts.forEach(x=>x.classList.toggle('vu',x===p));const d=p.dataset,e=document.createElement('p'),t=document.createElement('strong');t.append(lien(p));
  e.append(t,` (${d.niveau}, ${d.etat.toLowerCase()}). ${d.sujet}. `);const pre=d.pre.split(' ').filter(Boolean);
  if(pre.length){e.append('À lire avant : ');pre.forEach((k,i)=>e.append(i?', ':'',lien(parId[k])));e.append('.');}else e.append('Aucun prérequis.');fiche.replaceChildren(e);};
 pts.forEach(p=>{p.addEventListener('pointerenter',e=>e.pointerType==='mouse'&&voir(p));p.addEventListener('focus',()=>voir(p));
  /* Sur un petit écran, le premier appui montre la fiche ; le lien de la fiche ouvre la page. */
  p.addEventListener('click',e=>{if(etroit.matches&&e.detail){e.preventDefault();voir(p);}});});
 btns.forEach(b=>b.addEventListener('click',()=>choisir(b,true)));
 choisir(btns[0],true);new ResizeObserver(()=>tracer(false)).observe(carte);if(document.fonts)document.fonts.ready.then(()=>tracer(false));
});
document.querySelectorAll('.tri').forEach(t=>t.addEventListener('click',e=>{const b=e.target.closest('button');if(!b)return;
 t.querySelectorAll('button').forEach(x=>x.setAttribute('aria-pressed',x===b));
 document.querySelectorAll('.collection').forEach(c=>{let n=0;c.querySelectorAll('li').forEach(l=>{l.hidden=!!b.value&&l.dataset.niveau!==b.value;n+=!l.hidden;});c.hidden=!n;});}));
/* Une formule plus large que l'écran défile aussi au clavier. */
document.querySelectorAll('math[display=block],.math.display').forEach(m=>{if(m.scrollWidth>m.clientWidth+1)m.tabIndex=0;});
})();
