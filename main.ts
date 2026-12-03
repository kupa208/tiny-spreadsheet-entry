import fs from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const E=c=>({e:c}),J=v=>v&&v.e;
const EV=E('#VALUE!'),EN=E('#NUM!'),ED=E('#DIV/0!'),EA=E('#N/A'),ER=E('#REF!'),EM=E('#NAME?'),EC=E('#CIRC!');
const BM=Object.assign(Object.create(null),{TRUE:true,FALSE:false});
const TK=/\s*(?:(\d+\.?\d*)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/gy;
const PR={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5};
function parse(s){TK.lastIndex=0;const t=[...s.matchAll(TK)];let i=0;const RC=[];
const op=v=>t[i]?.[5]==v;
function ex(m){let a=sg();while(t[i]&&PR[t[i][5]]>=m){const o=t[i++][5];a=['b',o,a,ex(PR[o]+1)];}return a;}
function pr(){const x=t[i++];
if(x[1])return['l',+x[1]];
if(x[2])return['l',x[2].slice(1,-1).replaceAll('""','"')];
if(x[3]){const[p,q=p]=x[3].replaceAll('$','').split(':').map(u=>[u.charCodeAt(0)-64,+u.slice(1)]);
const n=['g',[Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1])],p===q];
RC.push(n);return n;}
if(x[4]){const w=x[4].toUpperCase();
if(op('(')){i++;const as=[];if(!op(')'))do{as.push(ex(1));}while(op(',')?++i:0);i++;return['f',w,as];}
const b=BM[w];return b!==undefined?['l',b]:['w',w];}
const e=ex(1);i++;return e;}
function sg(){let a;
if(op('-')||op('+')){const o=t[i++][5];a=['u',o,sg()];}else a=pr();
while(op('%')){i++;a=['p',a];}
return a;}
return[ex(1),RC];}
const NR=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const tn=v=>typeof v=='number'?v:v==null?0:J(v)?v:typeof v=='boolean'?v?1:0:(m=>m?+m[1]/(m[2]?100:1):EV)(NR.exec(v));
const tt=v=>typeof v=='string'?v:v==null?'':J(v)?v:typeof v=='boolean'?(v?'TRUE':'FALSE'):''+ +v.toPrecision(15);
const tb=v=>typeof v=='boolean'?v:J(v)?v:v==null?false:typeof v=='number'?v!==0:BM[v.toUpperCase()]??EV;
const fin=x=>Number.isFinite(x)?x:EN,tr=v=>J(v)?v:Math.trunc(v);
const rk=v=>typeof v=='number'?0:typeof v=='string'?1:2;
function ord(a,b){if(a==null)a=[0,'',false][rk(b)];if(b==null)b=[0,'',false][rk(a)];
const p=rk(a),q=rk(b);if(p!=q)return p<q?-1:1;
if(p==1){a=a.toLowerCase();b=b.toLowerCase();}
return a<b?-1:a>b?1:0;}
const rect=n=>n[0]=='g'?n[1]:null;
function look(v,l,t){let f=-1;
for(let k=0;k<l.length;k++){const x=l[k];if(x==null||J(x)||rk(x)!=rk(v))continue;const o=ord(x,v);
if(t==0){if(o==0)return k;}else if(t==1?o<=0:o>=0)f=k;else break;}
return f;}
function sheet(cs){const G=new Map();
for(const cl of cs){cl.content[0]=='='?(cl.f=1,cl.a=parse(cl.content.slice(1)),cl.v=undefined,cl.circ=0):
(cl.f=0,cl.v=cl.content[0]=="'"?cl.content.slice(1):BM[cl.content]??(/^-?\d+(\.\d+)?$/.test(cl.content)?+cl.content:cl.content));
G.set(cl.r*32+cl.c,cl);}
const forms=cs.filter(x=>x.f);
for(const f of forms){f.d=forms.filter(g=>f.a[1].some(s=>{const q=s[1];
return g.c>=q[0]&&g.c<=q[2]&&g.r>=q[1]&&g.r<=q[3];}));
f.a=f.a[0];}
for(const f of forms){const seen=new Set(),st=[...f.d];
while(st.length){const x=st.pop();if(x===f){f.circ=1;break;}
if(!seen.has(x)){seen.add(x);st.push(...x.d);}}}
function cv(c,r){const x=G.get(r*32+c);
if(!x)return null;if(!x.f)return x.v;if(x.circ)return EC;
if(x.v===undefined)x.v=ev(x.a)??0;
return x.v;}
const cells=q=>{const o=[];for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)o.push(cv(c,r));return o;};
function nums(as){const o=[];
for(const a of as){const q=rect(a);
if(q){for(const v of cells(q)){if(J(v))return v;if(typeof v=='number')o.push(v);}}
else{const v=tn(ev(a));if(J(v))return v;o.push(v);}}
return o;}
const ag=(a,f)=>{const x=nums(a);return J(x)?x:f(x);};
function side(a,l){const t=tt(ev(a[0]));if(J(t))return t;
const n=a.length==2?tr(tn(ev(a[1]))):1;if(J(n))return n;if(n<0)return EV;
return l?t.slice(0,n):n===0?'':t.slice(-n);}
function part(a,k){let n=tn(ev(a[0]));if(J(n))return n;
n=Math.floor(n);if(n<61||n>2958465)return EN;
const d=new Date((n-25569)*864e5);return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k];}
function vm(a,vl){const v=ev(a[0]);if(J(v))return v;if(v===null)return EA;
const q=rect(a[1]);if(q===null)return EV;
if(vl){const c=tr(tn(ev(a[2])));if(J(c))return c;
const ap=a.length==4?tb(ev(a[3])):true;if(J(ap))return ap;
if(c<1)return EV;if(c>q[2]-q[0]+1)return ER;
const k=look(v,cells([q[0],q[1],q[0],q[3]]),ap?1:0);
return k<0?EA:cv(q[0]+c-1,q[1]+k);}
let t=1;if(a.length==3){t=tr(tn(ev(a[2])));if(J(t))return t;t=Math.sign(t);}
if(q[1]!=q[3]&&q[0]!=q[2])return EA;
const k=look(v,cells(q),t);return k<0?EA:k+1;}
const F={
SUM:a=>ag(a,x=>fin(x.reduce((s,v)=>s+v,0))),
AVERAGE:a=>ag(a,x=>x.length?fin(x.reduce((s,v)=>s+v,0)/x.length):ED),
MIN:a=>ag(a,x=>x.length?x.reduce((m,v)=>v<m?v:m):0),
MAX:a=>ag(a,x=>x.length?x.reduce((m,v)=>v>m?v:m):0),
COUNT(a){let n=0;
for(const g of a){const q=rect(g);
if(q)for(const v of cells(q))n+=typeof v=='number'?1:0;
else{const v=ev(g);n+=typeof v=='number'||typeof v=='boolean'||(typeof v=='string'&&!J(tn(v)))?1:0;}}
return n;},
IF(a){const c=tb(ev(a[0]));
return J(c)?c:c?ev(a[1]):a.length==3?ev(a[2]):false;},
VLOOKUP:a=>vm(a,1),
INDEX(a){const q=rect(a[0]);if(q===null)return EV;
let r=tr(tn(ev(a[1])));if(J(r))return r;let c=1;
if(a.length==3){c=tr(tn(ev(a[2])));if(J(c))return c;}
else if(q[1]==q[3]&&q[2]>q[0]){c=r;r=1;}
if(r<1||c<1)return EV;if(r>q[3]-q[1]+1||c>q[2]-q[0]+1)return ER;
return cv(q[0]+c-1,q[1]+r-1);},
MATCH:a=>vm(a,0),
CONCAT(a){let s='';
for(const g of a){const q=rect(g);
for(const v of q?cells(q):[ev(g)]){const t=tt(v);if(J(t))return t;s+=t;}}
return s;},
LEFT:a=>side(a,true),
RIGHT:a=>side(a,false),
LEN(a){const t=tt(ev(a[0]));return J(t)?t:t.length;},
DATE(a){const p=a.map(g=>tr(tn(ev(g))));
for(const x of p)if(J(x))return x;
const s=Date.UTC(p[0],p[1]-1,p[2])/864e5+25569;
return p[0]<1900||p[0]>9999||s<61||s>2958465?EN:s;},
YEAR:a=>part(a,0),
MONTH:a=>part(a,1),
DAY:a=>part(a,2)};
const AR={IF:23,VLOOKUP:34,INDEX:23,MATCH:23,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11};
function ev(n){switch(n[0]){
case'l':return n[1];
case'g':return n[2]?cv(n[1][0],n[1][1]):EV;
case'w':return EM;
case'u':{const v=ev(n[2]);if(n[1]=='+')return v;const x=tn(v);return J(x)?x:x===0?0:-x;}
case'p':{const x=tn(ev(n[1]));return J(x)?x:x/100;}
case'f':{const f=F[n[1]];if(!f)return EM;const r=AR[n[1]];
if(r&&(n[2].length<(r/10|0)||n[2].length>r%10))return EV;
return f(n[2]);}
case'b':{
const o=n[1],a=ev(n[2]),b=ev(n[3]);
if(o=='&'){const s=tt(a);if(J(s))return s;const t=tt(b);return J(t)?t:s+t;}
if('<=>'.includes(o[0])){if(J(a))return a;if(J(b))return b;const q=ord(a,b);
return o=='='?q==0:o=='<>'?q!=0:o=='<'?q<0:o=='>'?q>0:o=='<='?q<=0:q>=0;}
const x=tn(a);if(J(x))return x;const y=tn(b);if(J(y))return y;
if(o=='^'){if(x===0&&y===0)return EN;if(x===0&&y<0)return ED;const p=x**y;return p!=p?EN:fin(p);}
if(o=='/')return y===0?ED:fin(x/y);
return fin(o=='+'?x+y:o=='-'?x-y:x*y);}}}
return cv;}
for(const id of fs.readdirSync(I).sort()){
const cs=fs.readFileSync(I+'/'+id+'/workbook.txt','utf8').split('\n').filter(w=>w).map(ln=>{const t=ln.indexOf('\t');
return{ref:ln.slice(0,t),c:ln.charCodeAt(0)-64,r:+ln.slice(1,t),content:ln.slice(t+1)};});
const va=sheet(cs);let out='';
for(const cl of cs)if(cl.content[0]=='='){const v=va(cl.c,cl.r);
out+=cl.ref+'\t'+(J(v)?v.e:typeof v=='string'?JSON.stringify(v):typeof v=='boolean'?(v?'TRUE':'FALSE'):''+(v||0))+'\n';}
fs.mkdirSync(O+'/'+id,{recursive:true});fs.writeFileSync(O+'/'+id+'/values.txt',out);}
