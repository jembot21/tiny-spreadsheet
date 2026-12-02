import * as fs from 'node:fs';
const E=s=>({code:'#'+s}),V=E('VALUE!'),R=E('REF!'),N=E('NUM!'),D=E('DIV/0!'),A=E('N/A'),C=E('CIRC!'),H=E('NAME?');
const err=v=>v!==null&&typeof v==='object',ok=v=>{if(err(v))throw v;return v};
function num(v){ok(v);if(v===null)return 0;if(typeof v!=='string')return +v;const m=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[Ee][+-]?\d+)?)\s*(%?)\s*$/.exec(v);if(!m)throw V;return Number(m[1])/(m[2]?100:1)}
function str(v){ok(v);switch(typeof v){case 'string':return v;case 'boolean':return v?'TRUE':'FALSE';case 'number':return String(+v.toPrecision(15));default:return ''}}
function bool(v){ok(v);if(typeof v!=='string')return v!==null&&+v!==0;if(/^true$/i.test(v))return true;if(/^false$/i.test(v))return false;throw V}
const fin=v=>{if(!Number.isFinite(v))throw N;return v};
function cmp(a,b){if(a===null)a=typeof b==='string'?'':typeof b==='boolean'?false:0;if(b===null)b=typeof a==='string'?'':typeof a==='boolean'?false:0;let x=typeof a,y=typeof b;if(x!==y)return ['number','string','boolean'].indexOf(x)-['number','string','boolean'].indexOf(y);if(x==='string')a=a.toLowerCase(),b=b.toLowerCase();return a<b?-1:a>b?1:0}
const addr=s=>[s.charCodeAt(0)-65,+s.slice(1)],id=(c,r)=>r*26+c;
function parse(s){
const t=s.match(/\d+(?:\.\d+)?|"(?:[^"]|"")*"|\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?(?![A-Za-z0-9_.(])|[A-Za-z_][A-Za-z0-9_.]*|<>|<=|>=|[-+*/^&=<>%(),]/g)||[];let p=0;
const levels={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5};
function expr(min=1){let s=t[p++],n;
if(s==='+'||s==='-')n={op:s==='+'?'pos':'neg',a:[expr(7)]};
else if(s==='('){n=expr();p++}
else if(/^\d/.test(s))n={v:+s};
else if(s[0]==='"')n={v:s.slice(1,-1).replaceAll('""','"')};
else if(t[p]!=='('&&/^\$?[A-Z]\$?[1-9]\d{0,2}(?::|$)/.test(s)){let a=s.replaceAll('$','').split(':'),u=addr(a[0]),v=addr(a[1]||a[0]);n={q:[Math.min(u[0],v[0]),Math.min(u[1],v[1]),Math.max(u[0],v[0]),Math.max(u[1],v[1])],one:a.length===1}}
else if(t[p]==='('){p++;let a=[];while(t[p]!==')'){a.push(expr());if(t[p]!==',')break;p++}p++;n={fn:s.toUpperCase(),a}}
else n=s.toUpperCase()==='TRUE'?{v:true}:s.toUpperCase()==='FALSE'?{v:false}:{v:H};
for(;;){s=t[p];if(s==='%'&&min<=6){p++;n={op:'percent',a:[n]};continue}let k=levels[s]||0;if(k<min)break;p++;n={op:s,a:[n,expr(k+1)]}}return n}
return expr()}
function sheet(text){
let cells=new Map(),forms=[];
for(const line of text.split('\n')){if(!line)continue;let tab=line.indexOf('\t'),ref=line.slice(0,tab),s=line.slice(tab+1),[c,r]=addr(ref),f={ref,c,r};
if(s.startsWith('=')){f.t=parse(s.slice(1));forms.push(f)}else f.v=s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?Number(s):s;cells.set(id(c,r),f)}
let size=forms.length,paths=new Uint8Array(size*size);
function deps(n,i){if(n.q){let[a,b,c,d]=n.q;forms.forEach((f,j)=>{if(f.c>=a&&f.c<=c&&f.r>=b&&f.r<=d)paths[i*size+j]=1})}for(const a of n.a||[])deps(a,i)}
forms.forEach((f,i)=>deps(f.t,i));
for(let k=0;k<size;k++)for(let i=0;i<size;i++)if(paths[i*size+k])for(let j=0;j<size;j++)paths[i*size+j]|=paths[k*size+j];
forms.forEach((f,i)=>{if(paths[i*size+i])f.v=C});
function get(c,r){let f=cells.get(id(c,r));if(!f)return null;if(!('v'in f))f.v=ev(f.t)??0;return f.v}
function scan(q){let[a,b,c,d]=q,out=[];for(let r=b;r<=d;r++)for(let col=a;col<=c;col++)out.push(get(col,r));return out}
const int=n=>Math.trunc(num(ev(n)));
function ev(n){try{
if('v'in n)return n.v;
if(n.q)return n.one?get(n.q[0],n.q[1]):V;
if(n.fn)return call(n.fn,n.a);
let a=ev(n.a[0]);
if(n.op==='pos')return a;
if(n.op==='neg')return -num(a);
if(n.op==='percent')return num(a)/100;
let b=ev(n.a[1]),o=n.op;
if(o==='&')return str(a)+str(b);
if(['=','<>','<','>','<=','>='].includes(o)){ok(a);ok(b);let c=cmp(a,b);return o==='='?c===0:o==='<>'?c!==0:o==='<'?c<0:o==='>'?c>0:o==='<='?c<=0:c>=0}
a=num(a);b=num(b);
if(o==='+')return fin(a+b);if(o==='-')return fin(a-b);if(o==='*')return fin(a*b);if(o==='/'){if(b===0)throw D;return fin(a/b)}
if(a===0){if(b===0)throw N;if(b<0)throw D}return fin(a**b);
}catch(e){if(err(e)&&e.code)return e;throw e}}
function call(f,a){let l=a.length;
const need=(lo,hi=lo)=>{if(l<lo||l>hi)throw V},v=i=>ev(a[i]);
if(['SUM','AVERAGE','MIN','MAX','COUNT','CONCAT'].includes(f)){
let ns=[],s='',count=0;
for(const n of a)for(const x of n.q?scan(n.q):[ev(n)]){
if(f==='COUNT'){if(typeof x==='number')count++;else if(!n.q&&(typeof x==='boolean'||typeof x==='string')){try{num(x);count++}catch{}}}
else if(f==='CONCAT')s+=str(x);
else{ok(x);if(!n.q)ns.push(num(x));else if(typeof x==='number')ns.push(x)}}
if(f==='COUNT')return count;if(f==='CONCAT')return s;
if(f==='MIN'||f==='MAX'){let best=ns.length?ns[0]:0;for(const x of ns)if(f==='MIN'?x<best:x>best)best=x;return best}
let sum=ns.reduce((a,b)=>a+b,0);if(f==='SUM')return fin(sum);if(!ns.length)throw D;return fin(sum/ns.length)}
if(f==='IF'){need(2,3);return bool(v(0))?v(1):l===3?v(2):false}
if(f==='INDEX'){need(2,3);let q=a[0].q;if(!q)throw V;let[x,y,c,d]=q,r=int(a[1]),col=l===3?int(a[2]):1;if(l===2&&y===d&&x<c)col=r,r=1;if(r<1||col<1)throw V;if(r>d-y+1||col>c-x+1)throw R;return get(x+col-1,y+r-1)}
if(f==='MATCH'||f==='VLOOKUP'){
let match=f==='MATCH';need(match?2:3,match?3:4);let target=ok(v(0));if(target===null)throw A;let q=a[1].q;if(!q)throw V;let[x,y,c,d]=q,mode=1,col;
if(match){if(l===3)mode=Math.sign(int(a[2]));if(x!==c&&y!==d)throw A}
else{col=int(a[2]);if(l===4)mode=+bool(v(3));if(col<1)throw V;if(col>c-x+1)throw R}
let list=scan(match?q:[x,y,x,d]),found=-1;
for(let i=0;i<list.length;i++){let b=list[i];if(b===null||err(b)||typeof b!==typeof target)continue;let o=cmp(b,target);if(mode===0){if(o===0){found=i;break}}else if(mode===1?o<=0:o>=0)found=i;else break}
if(found<0)throw A;return match?found+1:get(x+col-1,y+found)}
if(f==='LEFT'||f==='RIGHT'||f==='LEN'){need(1,f==='LEN'?1:2);let s=str(v(0));if(f==='LEN')return s.length;let n=l===2?int(a[1]):1;if(n<0)throw V;return f==='LEFT'?s.slice(0,n):n===0?'':s.slice(-n)}
if(f==='DATE'){need(3);let[y,m,d]=a.map(int);if(y<1900||y>9999)throw N;let t=y*12+(m-1);y=Math.floor(t/12);m=t-y*12+1;y-=m<=2?1:0;let e=Math.floor(y/400),z=y-e*400,s=e*146097+(z*365+Math.floor(z/4)-Math.floor(z/100)+Math.floor((153*(m+(m>2?-3:9))+2)/5))-719468+(d-1)+25569;if(s<61||s>2958465)throw N;return s}
if(['YEAR','MONTH','DAY'].includes(f)){need(1);let s=Math.floor(num(v(0)));if(s<61||s>2958465)throw N;let d=new Date((s-25569)*86400000);return f==='YEAR'?d.getUTCFullYear():f==='MONTH'?d.getUTCMonth()+1:d.getUTCDate()}
throw H}
return forms.map(f=>{let v=get(f.c,f.r);return f.ref+'\t'+(err(v)?v.code:typeof v==='string'?JSON.stringify(v):typeof v==='boolean'?v?'TRUE':'FALSE':String(v))+'\n'}).join('')}
const input=process.env.MAKEFUN_INPUT_DIR??'/input',output=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for(const n of fs.readdirSync(input).sort()){fs.mkdirSync(output+'/'+n,{recursive:true});fs.writeFileSync(output+'/'+n+'/values.txt',sheet(fs.readFileSync(input+'/'+n+'/workbook.txt','utf8')))}
