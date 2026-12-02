import fs from'node:fs';
const VA='#VALUE!',NU='#NUM!',DI='#DIV/0!',NA='#N/A',RF='#REF!',CI='#CIRC!',NM='#NAME?';
const F=c=>({e:c}),Y=v=>v?.e,fin=x=>isFinite(x)?x:F(NU),X=()=>{throw 0};
const NT=/^\s*([+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?)\s*(%?)\s*$/;
const N=v=>{if(v===null)return 0;if(typeof v!='string')return Y(v)?v:typeof v=='boolean'?v?1:0:v;const m=NT.exec(v);return m?m[5]?+m[1]/100:+m[1]:F(VA)};
const nT=n=>n===0?'0':''+ +n.toPrecision(15);
const T=v=>v===null?'':typeof v=='string'?v:Y(v)?v:typeof v=='number'?nT(v):v?'TRUE':'FALSE';
const B=v=>{if(typeof v!='string')return Y(v)?v:v===null?false:typeof v=='boolean'?v:v!==0;return/^true$/i.test(v)?true:/^false$/i.test(v)?false:F(VA)};
const rk=v=>typeof v=='number'?0:typeof v=='string'?1:2;
function ord(a,b){const z=[0,'',false];if(a===null)a=z[rk(b)];else if(b===null)b=z[rk(a)];const x=rk(a),y=rk(b);if(x!==y)return x<y?-1:1;if(x===1){const p=a.toLowerCase(),q=b.toLowerCase();return p<q?-1:p>q?1:0}return+a<+b?-1:+a>+b?1:0}
const cc=s=>[s.charCodeAt(0)&31,+s.slice(1)];
const TR=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|([A-Z][1-9]\d{0,2}(?::[A-Z][1-9]\d{0,2})?)|([A-Za-z]+)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const toks=s=>{const o=[];let i=0;while(i<s.length){if(!s.slice(i).trim())break;TR.lastIndex=i;const m=TR.exec(s);if(!m)X();i=TR.lastIndex;let k=1;while(m[k]===undefined)k++;o.push([k-1,k==1?+m[1]:k==2?m[2].slice(1,-1).replaceAll('""','"'):k==3?m[3]:k==4?m[4].toUpperCase():m[5]])}return o};
const LV=['<=<>=>','&','+-','*/','^'];
let DP;
const parse=s=>{DP=[];const ts=toks(s.replaceAll('$',''));let i=0;const op=v=>{const t=ts[i];return t&&t[0]==4&&t[1]==v};
function ex(l){const n=l>3?un:()=>ex(l+1);let a=n();for(;;){const t=ts[i];if(!t||t[0]!=4||!LV[l].includes(t[1]))return a;const o=t[1];i++;a=[5,o,a,n()]}return a}
function un(){if(op('+')){i++;return un()}let a;if(op('-')){i++;a=[6,un()]}else a=pr();while(op('%')){i++;a=[7,a]}return a}
function pr(){const t=ts[i++];if(!t)X();if(t[0]<2)return[0,t[1]];if(t[0]==2){const p=t[1].split(':');if(p.length<2)return DP[DP.push([1,...cc(p[0])])-1];const a=cc(p[0]),b=cc(p[1]);return DP[DP.push([2,Math.min(a[0],b[0]),Math.min(a[1],b[1]),Math.max(a[0],b[0]),Math.max(a[1],b[1])])-1]}if(t[0]==3){if(op('(')){i++;const a=[];while(!op(')')){a.push(ex(0));if(!op(','))break;i++}if(!op(')'))X();i++;return[4,t[1],a]}return t[1]=='TRUE'||t[1]=='FALSE'?[0,t[1]=='TRUE']:[3,t[1]]}if(t[1]=='('){const e=ex(0);if(!op(')'))X();i++;return e}X()}
const tr=ex(0);if(i<ts.length)X();return tr};
const C=s=>s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
const solve=text=>{const at=[];
for(const ln of text.split('\n').slice(0,-1)){const[ref,ct]=ln.split('\t');const[c,r]=cc(ref);const f=ct[0]=='=';at[r*32+c]={c,r,ref,f,ast:f?parse(ct.slice(1)):null,dp:DP,v:f?void 0:C(ct)}}
const fs=at.filter(x=>x.f);
for(const x of fs){const out=[];for(const q of x.dp){if(q[0]==1){const y=at[q[2]*32+q[1]];if(y&&y.f)out.push(y)}else for(const y of fs)if(y.c>=q[1]&&y.c<=q[3]&&y.r>=q[2]&&y.r<=q[4])out.push(y)}x.dp=out}
const circ=new Set();
const d=(y,x,s)=>y===x||!s.has(y)&&s.add(y)&&y.dp.some(z=>d(z,x,s));
for(const x of fs){const s=new Set();if(x.dp.some(y=>d(y,x,s)))circ.add(x)}
const cv=(c,r)=>{const x=at[r*32+c];if(!x)return null;if(!x.f)return x.v;if(circ.has(x))return F(CI);if(x.v===undefined){x.v=ev(x.ast);if(x.v===null)x.v=0}return x.v};
const rc=n=>n[0]==2?n:n[0]==1?[2,n[1],n[2],n[1],n[2]]:null;
const co=q=>{const o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(cv(c,r));return o};
const ar=(a,l,h)=>a.length<l|a.length>h;
function lk(v,ls,t){let f=-1;for(let k=0;k<ls.length;k++){const x=ls[k];if(x===null||Y(x)||rk(x)!==rk(v))continue;const o=ord(x,v);if(t===0){if(o===0)return k}else if(t===1?o<=0:o>=0)f=k;else break}return f}
const wh=v=>Y(v)?v:v|0;
const ag=(a,f)=>{const o=[];for(const q of a){const r=rc(q);if(r){for(const v of co(r)){if(Y(v))return v;if(typeof v=='number')o.push(v)}}else{const v=N(ev(q));if(Y(v))return v;o.push(v)}}return f(o)};
const ev=n=>{switch(n[0]){case 0:return n[1];case 1:return cv(n[1],n[2]);case 2:return F(VA);case 3:return F(NM);case 6:{const x=N(ev(n[1]));return Y(x)?x:-x||0}case 7:{const x=N(ev(n[1]));return Y(x)?x:x/100}case 4:{const fn=FN[n[1]];return fn?fn(n[2]):F(NM)}case 5:return bn(n[1],ev(n[2]),ev(n[3]))}};
function bn(o,a,b){if(o=='&'){const s=T(a);if(Y(s))return s;const t=T(b);return Y(t)?t:s+t}if('+-*/^'.includes(o)){const x=N(a);if(Y(x))return x;const y=N(b);if(Y(y))return y;if(o=='+')return fin(x+y);if(o=='-')return fin(x-y);if(o=='*')return fin(x*y);if(o=='/')return y===0?F(DI):fin(x/y);if(x===0&&y===0)return F(NU);if(x===0&&y<0)return F(DI);const p=x**y;return p!=p?F(NU):fin(p)}if(Y(a))return a;if(Y(b))return b;const r=ord(a,b);return o=='='?r==0:o=='<>'?r!=0:o=='<'?r<0:o=='>'?r>0:o=='<='?r<=0:r>=0}
const cn=v=>typeof v=='number'||typeof v=='boolean'||typeof v=='string'&&!Y(N(v));
const FN={__proto__:null,
SUM(a){return ag(a,x=>fin(x.reduce((s,v)=>s+v,0)))},
AVERAGE(a){return ag(a,x=>x.length?fin(x.reduce((s,v)=>s+v,0)/x.length):F(DI))},
MIN(a){return ag(a,x=>x.length?Math.min(...x):0)},
MAX(a){return ag(a,x=>x.length?Math.max(...x):0)},
COUNT(a){let n=0;for(const q of a){const r=rc(q);if(r){for(const v of co(r))if(typeof v=='number')n++}else if(cn(ev(q)))n++}return n},
IF(a){if(ar(a,2,3))return F(VA);const c=B(ev(a[0]));if(Y(c))return c;if(c)return ev(a[1]);return a.length==3?ev(a[2]):false},
VLOOKUP(a){if(ar(a,3,4))return F(VA);const v=ev(a[0]);if(Y(v))return v;if(v===null)return F(NA);const q=rc(a[1]);if(!q)return F(VA);const col=wh(N(ev(a[2])));if(Y(col))return col;const ap=a.length==4?B(ev(a[3])):true;if(Y(ap))return ap;if(col<1)return F(VA);if(col>q[3]-q[1]+1)return F(RF);const k=lk(v,co([2,q[1],q[2],q[1],q[4]]),ap?1:0);if(k<0)return F(NA);return cv(q[1]+col-1,q[2]+k)},
INDEX(a){if(ar(a,2,3))return F(VA);const q=rc(a[0]);if(!q)return F(VA);let row=wh(N(ev(a[1])));if(Y(row))return row;let col=1;if(a.length==3){col=wh(N(ev(a[2])));if(Y(col))return col}else if(q[2]==q[4]&&q[3]>q[1]){col=row;row=1}if(row<1||col<1)return F(VA);if(row>q[4]-q[2]+1||col>q[3]-q[1]+1)return F(RF);return cv(q[1]+col-1,q[2]+row-1)},
MATCH(a){if(ar(a,2,3))return F(VA);const v=ev(a[0]);if(Y(v))return v;if(v===null)return F(NA);const q=rc(a[1]);if(!q)return F(VA);let t=1;if(a.length==3){t=wh(N(ev(a[2])));if(Y(t))return t;t=Math.sign(t)}if(q[2]!=q[4]&&q[1]!=q[3])return F(NA);const k=lk(v,co(q),t);return k<0?F(NA):k+1},
CONCAT(a){let s='';for(const q of a){const r=rc(q);for(const v of r?co(r):[ev(q)]){const t=T(v);if(Y(t))return t;s+=t}}return s},
LEFT(a){return sd(a,true)},
RIGHT(a){return sd(a,false)},
LEN(a){if(ar(a,1,1))return F(VA);const t=T(ev(a[0]));return Y(t)?t:t.length},
DATE(a){if(ar(a,3,3))return F(VA);const p=a.map(q=>wh(N(ev(q))));for(const x of p)if(Y(x))return x;const[y,m,d]=p;if(y<1900||y>9999)return F(NU);const mo=y*12+m-1,yy=mo/12|0;if(yy<1900||yy>9999)return F(NU);const s=Date.UTC(yy,mo-yy*12,1)/864e5+d-1+25569;if(s<61||s>2958465)return F(NU);return s},
YEAR(a){return pt(a,0)},
MONTH(a){return pt(a,1)},
DAY(a){return pt(a,2)}};
function sd(a,l){if(ar(a,1,2))return F(VA);const t=T(ev(a[0]));if(Y(t))return t;const n=a.length==2?wh(N(ev(a[1]))):1;if(Y(n))return n;if(n<0)return F(VA);return l?t.slice(0,n):n==0?'':t.slice(-n)}
function pt(a,k){if(ar(a,1,1))return F(VA);let n=N(ev(a[0]));if(Y(n))return n;n|=0;if(n<61||n>2958465)return F(NU);return+new Date((n-25569)*864e5).toJSON().slice(0,10).split('-')[k]}
const fm=v=>typeof v=='number'?String(v===0?0:v):Y(v)?v.e:typeof v=='boolean'?(v?'TRUE':'FALSE'):typeof v=='string'?JSON.stringify(v):'0';
return fs.map(x=>x.ref+'\t'+fm(cv(x.c,x.r))+'\n').join('');
}
const{MAKEFUN_INPUT_DIR:IN='/input',MAKEFUN_OUTPUT_DIR:OUT='/output'}=process.env;
for(const id of fs.readdirSync(IN).sort()){const o=OUT+'/'+id;fs.mkdirSync(o,{recursive:true});fs.writeFileSync(o+'/values.txt',solve(fs.readFileSync(IN+'/'+id+'/workbook.txt','utf8')))}
