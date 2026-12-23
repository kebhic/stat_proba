/* Lois de probabilité : densité, fonction de répartition, quantile, moments. Aucune dépendance. */
(function(racine){
const G=[676.5203681218851,-1259.1392167224028,771.32342877765313,-176.61502916214059,12.507343278686905,-.13857109526572012,9.9843695780195716e-6,1.5056327351493116e-7];
function lg(z){if(z<.5)return Math.log(Math.PI/Math.abs(Math.sin(Math.PI*z)))-lg(1-z);z-=1;let x=.99999999999980993;G.forEach((c,i)=>x+=c/(z+i+1));const t=z+7.5;return .5*Math.log(2*Math.PI)+(z+.5)*Math.log(t)-t+Math.log(x);}
/* gamma incomplète régularisée P(a,x) */
function gp(a,x){if(x<=0)return 0;if(x===Infinity)return 1;const k=Math.exp(-x+a*Math.log(x)-lg(a));
 if(x<a+1){let s=1/a,t=s;for(let n=1;n<2000;n++){t*=x/(a+n);s+=t;if(t<s*1e-15)break;}return s*k;}
 let b=x+1-a,c=1e300,d=1/b,h=d;for(let i=1;i<2000;i++){const an=-i*(i-a);b+=2;d=an*d+b;if(Math.abs(d)<1e-300)d=1e-300;c=b+an/c;if(Math.abs(c)<1e-300)c=1e-300;d=1/d;const e=d*c;h*=e;if(Math.abs(e-1)<1e-15)break;}return 1-k*h;}
/* bêta incomplète régularisée I_x(a,b) */
function bi(x,a,b){if(x<=0)return 0;if(x>=1)return 1;if(x>(a+1)/(a+b+2))return 1-bi(1-x,b,a);
 const k=Math.exp(lg(a+b)-lg(a)-lg(b)+a*Math.log(x)+b*Math.log1p(-x));let c=1,d=1-(a+b)*x/(a+1);if(Math.abs(d)<1e-300)d=1e-300;d=1/d;let h=d;
 for(let m=1;m<2000;m++){let n=m*(b-m)*x/((a+2*m-1)*(a+2*m));d=1+n*d;c=1+n/c;if(Math.abs(d)<1e-300)d=1e-300;if(Math.abs(c)<1e-300)c=1e-300;d=1/d;h*=d*c;
  n=-(a+m)*(a+b+m)*x/((a+2*m)*(a+2*m+1));d=1+n*d;c=1+n/c;if(Math.abs(d)<1e-300)d=1e-300;if(Math.abs(c)<1e-300)c=1e-300;d=1/d;const e=d*c;h*=e;if(Math.abs(e-1)<1e-15)break;}
 return h*k/a;}
const Phi=z=>z<0?.5*(1-gp(.5,z*z/2)):.5*(1+gp(.5,z*z/2)), lch=(n,k)=>lg(n+1)-lg(k+1)-lg(n-k+1), E=Math.exp,L=Math.log,inf=Infinity,NaN_=NaN;
const p=(k,lab,min,max,pas,v)=>({k,lab,min,max,pas,v});
const LOIS={
 binomiale:{nom:'Binomiale',d:1,par:[p('n','n',1,60,1,20),p('p','p',.05,.95,.05,.4)],supp:o=>[0,o.n],f:(x,o)=>E(lch(o.n,x)+x*L(o.p)+(o.n-x)*L(1-o.p)),F:(x,o)=>x<0?0:x>=o.n?1:bi(1-o.p,o.n-x,x+1),m:o=>o.n*o.p,v:o=>o.n*o.p*(1-o.p)},
 geometrique:{nom:'Géométrique',d:1,par:[p('p','p',.05,.95,.05,.25)],supp:()=>[1,inf],f:(x,o)=>o.p*(1-o.p)**(x-1),F:(x,o)=>x<1?0:1-(1-o.p)**x,m:o=>1/o.p,v:o=>(1-o.p)/o.p**2},
 binomialenegative:{nom:'Binomiale négative',d:1,par:[p('r','r',1,20,1,5),p('p','p',.1,.9,.05,.5)],supp:()=>[0,inf],f:(x,o)=>E(lg(x+o.r)-lg(o.r)-lg(x+1)+o.r*L(o.p)+x*L(1-o.p)),F:(x,o)=>x<0?0:bi(o.p,o.r,x+1),m:o=>o.r*(1-o.p)/o.p,v:o=>o.r*(1-o.p)/o.p**2},
 hypergeometrique:{nom:'Hypergéométrique',d:1,par:[p('N','N',20,100,1,50),p('K','K',1,20,1,15),p('n','n',1,20,1,10)],supp:o=>[Math.max(0,o.n+o.K-o.N),Math.min(o.n,o.K)],f:(x,o)=>E(lch(o.K,x)+lch(o.N-o.K,o.n-x)-lch(o.N,o.n)),m:o=>o.n*o.K/o.N,v:o=>o.n*o.K/o.N*(1-o.K/o.N)*(o.N-o.n)/(o.N-1)},
 poisson:{nom:'Poisson',d:1,par:[p('l','λ',.5,25,.5,4)],supp:()=>[0,inf],f:(x,o)=>E(-o.l+x*L(o.l)-lg(x+1)),F:(x,o)=>x<0?0:1-gp(x+1,o.l),m:o=>o.l,v:o=>o.l},
 uniforme:{nom:'Uniforme',par:[p('a','a',-5,0,.5,0),p('b','b',.5,5,.5,1)],supp:o=>[o.a,o.b],f:(x,o)=>x<o.a||x>o.b?0:1/(o.b-o.a),F:(x,o)=>x<o.a?0:x>o.b?1:(x-o.a)/(o.b-o.a),m:o=>(o.a+o.b)/2,v:o=>(o.b-o.a)**2/12},
 normale:{nom:'Normale',par:[p('m','μ',-5,5,.5,0),p('s','σ',.5,4,.1,1)],supp:()=>[-inf,inf],f:(x,o)=>E(-(((x-o.m)/o.s)**2)/2)/(o.s*Math.sqrt(2*Math.PI)),F:(x,o)=>Phi((x-o.m)/o.s),m:o=>o.m,v:o=>o.s**2},
 lognormale:{nom:'Log-normale',par:[p('m','μ',-1,2,.1,0),p('s','σ',.1,1.2,.05,.5)],supp:()=>[0,inf],f:(x,o)=>x<=0?0:E(-(((L(x)-o.m)/o.s)**2)/2)/(x*o.s*Math.sqrt(2*Math.PI)),F:(x,o)=>x<=0?0:Phi((L(x)-o.m)/o.s),m:o=>E(o.m+o.s**2/2),v:o=>(E(o.s**2)-1)*E(2*o.m+o.s**2)},
 exponentielle:{nom:'Exponentielle',par:[p('l','λ',.2,4,.1,1)],supp:()=>[0,inf],f:(x,o)=>x<0?0:o.l*E(-o.l*x),F:(x,o)=>x<0?0:1-E(-o.l*x),m:o=>1/o.l,v:o=>1/o.l**2},
 gamma:{nom:'Gamma',par:[p('a','a',.5,12,.5,3),p('l','λ',.2,4,.1,1)],supp:()=>[0,inf],f:(x,o)=>x<0||(x===0&&o.a!==1)?0:E(o.a*L(o.l)+(o.a-1)*L(x||1)-o.l*x-lg(o.a)),F:(x,o)=>gp(o.a,o.l*x),m:o=>o.a/o.l,v:o=>o.a/o.l**2},
 beta:{nom:'Bêta',par:[p('a','a',.5,12,.5,2),p('b','b',.5,12,.5,5)],supp:()=>[0,1],f:(x,o)=>x<=0||x>=1?0:E(lg(o.a+o.b)-lg(o.a)-lg(o.b)+(o.a-1)*L(x)+(o.b-1)*L(1-x)),F:(x,o)=>bi(x,o.a,o.b),m:o=>o.a/(o.a+o.b),v:o=>o.a*o.b/((o.a+o.b)**2*(o.a+o.b+1))},
 weibull:{nom:'Weibull',par:[p('k','k',.6,6,.1,1.8),p('s','s',.5,4,.1,1)],supp:()=>[0,inf],f:(x,o)=>x<=0?0:o.k/o.s*(x/o.s)**(o.k-1)*E(-((x/o.s)**o.k)),F:(x,o)=>x<=0?0:1-E(-((x/o.s)**o.k)),m:o=>o.s*E(lg(1+1/o.k)),v:o=>o.s**2*(E(lg(1+2/o.k))-E(2*lg(1+1/o.k)))},
 pareto:{nom:'Pareto',par:[p('a','α',.5,6,.1,2.5),p('m','m',.5,3,.1,1)],supp:o=>[o.m,inf],f:(x,o)=>x<o.m?0:o.a*o.m**o.a/x**(o.a+1),F:(x,o)=>x<o.m?0:1-(o.m/x)**o.a,m:o=>o.a>1?o.a*o.m/(o.a-1):inf,v:o=>o.a>2?o.m**2*o.a/((o.a-1)**2*(o.a-2)):o.a>1?inf:NaN_},
 logistique:{nom:'Logistique',par:[p('m','μ',-5,5,.5,0),p('s','s',.2,3,.1,1)],supp:()=>[-inf,inf],f:(x,o)=>{const u=E(-Math.abs(x-o.m)/o.s);return u/(o.s*(1+u)**2);},F:(x,o)=>1/(1+E(-(x-o.m)/o.s)),m:o=>o.m,v:o=>(o.s*Math.PI)**2/3},
 gumbel:{nom:'Gumbel',par:[p('m','μ',-3,5,.5,0),p('s','β',.3,3,.1,1)],supp:()=>[-inf,inf],f:(x,o)=>{const z=(x-o.m)/o.s;return E(-z-E(-z))/o.s;},F:(x,o)=>E(-E(-(x-o.m)/o.s)),m:o=>o.m+.5772156649015329*o.s,v:o=>(Math.PI*o.s)**2/6},
 khideux:{nom:'Khi-deux',par:[p('k','k',1,30,1,5)],supp:()=>[0,inf],f:(x,o)=>x<=0?0:E((o.k/2-1)*L(x)-x/2-o.k/2*L(2)-lg(o.k/2)),F:(x,o)=>gp(o.k/2,x/2),m:o=>o.k,v:o=>2*o.k},
 student:{nom:'Student',par:[p('k','k',1,40,1,5)],supp:()=>[-inf,inf],f:(x,o)=>E(lg((o.k+1)/2)-lg(o.k/2)-.5*L(o.k*Math.PI)-(o.k+1)/2*Math.log1p(x*x/o.k)),F:(x,o)=>{const t=.5*bi(o.k/(o.k+x*x),o.k/2,.5);return x>0?1-t:t;},m:o=>o.k>1?0:NaN_,v:o=>o.k>2?o.k/(o.k-2):o.k>1?inf:NaN_},
 fisher:{nom:'Fisher',par:[p('a','k₁',1,30,1,5),p('b','k₂',1,60,1,20)],supp:()=>[0,inf],f:(x,o)=>x<=0?0:E(lg((o.a+o.b)/2)-lg(o.a/2)-lg(o.b/2)+o.a/2*L(o.a/o.b)+(o.a/2-1)*L(x)-(o.a+o.b)/2*Math.log1p(o.a*x/o.b)),F:(x,o)=>x<=0?0:bi(o.a*x/(o.a*x+o.b),o.a/2,o.b/2),m:o=>o.b>2?o.b/(o.b-2):inf,v:o=>o.b>4?2*o.b**2*(o.a+o.b-2)/(o.a*(o.b-2)**2*(o.b-4)):o.b>2?inf:NaN_}
};
LOIS.hypergeometrique.F=(x,o)=>{let s=0;const a=LOIS.hypergeometrique.supp(o)[0];for(let k=a;k<=x;k++)s+=LOIS.hypergeometrique.f(k,o);return Math.min(1,s);};
/* plus petit x tel que F(x) >= u */
function quantile(l,u,o){let [a,b]=l.supp(o);if(l.d){let x=a;while(l.F(x,o)<u-1e-12&&x<b&&x<1e6)x++;return x;}
 if(a===-inf){a=-1;while(l.F(a,o)>u)a*=2;}if(b===inf){b=Math.max(1,a+1);while(l.F(b,o)<u&&b<1e300)b=b>0?b*2:1;}
 for(let i=0;i<200;i++){const m=(a+b)/2;if(m===a||m===b)break;l.F(m,o)<u?a=m:b=m;}return (a+b)/2;}
const api={LOIS,quantile,Phi,qnorm:u=>quantile(LOIS.normale,u,{m:0,s:1}),lg,gp,bi};
if(typeof module!=='undefined'&&module.exports)module.exports=api;else racine.Lois=api;
})(this);
