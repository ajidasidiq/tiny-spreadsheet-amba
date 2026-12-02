import*as F from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const ER=c=>['e',c],KY=(c,r)=>String.fromCharCode(65+c)+r,EP=Date.UTC(1899,11,30);
const ck=v=>isFinite(v)?['n',v]:ER('#NUM!');
const TN=s=>{s=s.trim();let p=/%$/.test(s);if(p)s=s.slice(0,-1);if(!/^[+-]?[\d.eE]+$/.test(s))return ER('#VALUE!');let v=+s;return v==v?['n',v/(p?100:1)]:ER('#VALUE!')};
const NM=v=>{let r=v[0]=='s'?TN(v[1]):v;return r[0]=='n'?r[1]:r[0]=='b'?r[1]?1:0:r[0]=='z'?0:r};
const TX=v=>v[0]=='s'?v[1]:v[0]=='z'?'':v[0]=='b'?v[1]?'TRUE':'FALSE':v[0]=='n'?''+ +v[1].toPrecision(15):v;
const BO=v=>{let b=v[0]=='b'?!!v[1]:v[0]=='n'?v[1]!=0:v[0]=='z'?!1:{true:!0,false:!1}[v[1].toLowerCase()];if(b===undefined)throw ER('#VALUE!');return b};
const CP=(a,b)=>{if(a[0]=='z')a=[b[0],b[0]=='s'?'':0];if(b[0]=='z')b=[a[0],a[0]=='s'?'':0];let d='nsb'.indexOf(a[0])-'nsb'.indexOf(b[0]);if(d)return d;if(a[0]=='n')return a[1]<b[1]?-1:a[1]>b[1]?1:0;if(a[0]=='s'){let x=a[1].toLowerCase(),y=b[1].toLowerCase();return x<y?-1:x>y?1:0}return a[1]==b[1]?0:a[1]?1:-1};
const AR={SUM:[1,99],AVERAGE:[1,99],MIN:[1,99],MAX:[1,99],COUNT:[1,99],CONCAT:[1,99],IF:[2,3],VLOOKUP:[3,4],INDEX:[2,3],MATCH:[2,3],LEFT:[1,2],RIGHT:[1,2],LEN:[1,1],DATE:[3,3],YEAR:[1,1],MONTH:[1,1],DAY:[1,1]};
const PS=f=>{let i=0,n=f.length,dr=[],rg=[];
const OP=[/^(<=|>=|<>|=|<|>)/,/^&/,/^[+-]/,/^[*/]/,/^\^/];
const EX=d=>{if(d>4)return SG();let l=EX(d+1);for(;;){let m=OP[d].exec(f.slice(i));if(!m)return l;i+=m[0].length;let r=EX(d+1);l=['o',m[0],l,r]}};
const rd=()=>{let m=/^\$?([A-Za-z])\$?([1-9]\d{0,2})/.exec(f.slice(i));if(!m)return null;i+=m[0].length;return[m[1].toUpperCase().charCodeAt(0)-65,+m[2]]};
const R=()=>{let c=f[i],x;
if(c=='"'){let m=/^"((?:""|[^"])*)"/.exec(f.slice(i));i+=m[0].length;x=['s',m[1].replaceAll('""','"')]}
else if(c=='('){i++;x=EX(0);i++}
else if(c>='0'&&c<='9'){let m=/^\d+(\.\d+)?/.exec(f.slice(i));i+=m[0].length;x=['n',+m[0]]}
else{let m=/^[\w$]+/.exec(f.slice(i));if(!m)return ER('#NAME?');let w=m[0];i+=w.length;
if(f[i]=='('){i++;let a=[];if(f[i]!=')')for(;;){a.push(EX(0));if(f[i]==','){i++;continue}break}i++;let u=w.toUpperCase();x=AR[u]?['c',u,a]:ER('#NAME?')}
else{let r=/^\$?([A-Za-z])\$?([1-9]\d{0,2})$/.exec(w);
if(!r){let u=w.toUpperCase();if(u=='TRUE')x=['b',1];else if(u=='FALSE')x=['b',0];else return ER('#NAME?')}
else{let cc=r[1].toUpperCase().charCodeAt(0)-65,rr=+r[2];dr.push([cc,rr]);
if(f[i]==':'){i++;let q=rd();if(!q)return ER('#NAME?');let c1=Math.min(cc,q[0]),c2=Math.max(cc,q[0]),r1=Math.min(rr,q[1]),r2=Math.max(rr,q[1]);rg.push([c1,r1,c2,r2]);x=['g',c1,r1,c2,r2]}
else x=['r',cc,rr]}}}
for(;;){if(f[i]=='%'){i++;x=['p',x]}else return x}};
const SG=()=>{if(f[i]=='-'||f[i]=='+'){let o=f[i++];return['u',o,SG()]}return R()};
return[EX(0),dr,rg]};
const solve=ls=>{
const cells={},ord=[];
for(let l of ls){if(!l)continue;let[rf,ct]=l.split('\t');
if(ct[0]=='='){let[a,d,g]=PS(ct.slice(1));cells[rf]={a,d,g};ord.push(rf)}
else cells[rf]={v:ct[0]=="'"?['s',ct.slice(1)]:ct=='TRUE'||ct=='FALSE'?['b',ct[0]=='T'?1:0]:/^-?\d+(\.\d+)?$/.test(ct)?['n',+ct]:['s',ct]}}
const ad=(s,k)=>{let c=cells[k];if(c&&c.a)s.push(k)};
const suc=k=>{let c=cells[k],s=[];for(let[cc,rr]of c.d)ad(s,KY(cc,rr));for(let[c1,r1,c2,r2]of c.g)for(let r=r1;r<=r2;r++)for(let cc=c1;cc<=c2;cc++)ad(s,KY(cc,r));return s};
for(let k of ord){let s=new Set([k]),st=suc(k);while(st.length){let x=st.pop();if(x==k){cells[k].y=1;break}if(!s.has(x)){s.add(x);st.push(...suc(x))}}}
const val=k=>{let c=cells[k];return c?c.v||c.y&&ER('#CIRC!')||c.m||(c.m=ev(c.a)):['z']};
const RC=a=>{if(a[0]=='r')return[KY(a[1],a[2])];if(a[0]=='g'){let k=[];for(let r=a[2];r<=a[4];r++)for(let c=a[1];c<=a[3];c++)k.push(KY(c,r));return k}return null};
const TB=t=>{if(t[0]!='r'&&t[0]!='g')throw ER('#VALUE!');return[t[0]=='r'?1:t[3]-t[1]+1,t[0]=='r'?1:t[4]-t[2]+1,t[1],t[2]]};
const LK=(v,ks,ty)=>{let b=-1;for(let i=0;i<ks.length;i++){let c=val(ks[i]);if(c[0]=='e'||c[0]=='z'||c[0]!=v[0])continue;let p=CP(c,v);if(ty==0){if(p==0)return i}else{if(ty==1?p>0:p<0)break;b=i}}return b};
const TH=v=>{if(v[0]=='e')throw v;return v};
const bn=x=>{let l=ev(x[2]);if(l[0]=='e')return l;let r=ev(x[3]);if(r[0]=='e')return r;let o=x[1];
if(o=='&')return['s',TX(l)+TX(r)];
if('=<><=>='.includes(o)){let c=CP(l,r);return['b',o=='='?c==0:o=='<>'?c!=0:o=='<'?c<0:o=='>'?c>0:o=='<='?c<=0:c>=0]}
let a=NM(l),b=NM(r);if(typeof a!='number')return a;if(typeof b!='number')return b;
if(o=='/')return b==0?ER('#DIV/0!'):ck(a/b);
if(o=='^')return a==0?(b==0?ER('#NUM!'):b<0?ER('#DIV/0!'):['n',0]):ck(Math.pow(a,b));
return ck(o=='+'?a+b:o=='-'?a-b:a*b)};
const pu=(x,k)=>{let v=ev(x[k]);if(v[0]=='e')return v;if(k==2&&x[1]=='+')return v;let m=NM(v);return typeof m=='number'?['n',k==1?m/100:-m]:m};
const fd=x=>{let nm=x[1],a=x[2],ar=AR[nm];if(a.length<ar[0]||a.length>ar[1])return ER('#VALUE!');
const na=j=>{let m=NM(TH(ev(a[j])));if(typeof m!='number')throw m;return Math.trunc(m)};
if(nm=='IF'){if(BO(TH(ev(a[0]))))return ev(a[1]);return a.length>2?ev(a[2]):['b',0]}
if('SUM,AVERAGE,MIN,MAX,COUNT,CONCAT'.includes(nm)){
let it=a.flatMap(q=>{let ks=RC(q);return ks?ks.map(k=>[val(k),1]):[[ev(q),0]]});
if(nm=='COUNT')return['n',it.filter(([v,r])=>v[0]=='n'||!r&&(v[0]=='b'||v[0]=='s'&&typeof NM(v)=='number')).length];
if(nm=='CONCAT'){let s='';for(let[v]of it){if(v[0]=='e')return v;s+=TX(v)}return['s',s]}
let ns=[];for(let[v,r]of it){if(v[0]=='e')return v;if(r){if(v[0]=='n')ns.push(v[1])}else{let m=NM(v);if(typeof m!='number')return m;ns.push(m)}}
if(nm=='SUM'||nm=='AVERAGE'){let t=ns.reduce((a,b)=>a+b,0);if(nm=='SUM')return ck(t);if(!ns.length)return ER('#DIV/0!');return ck(t/ns.length)}
return['n',ns.length?(nm=='MIN'?Math.min(...ns):Math.max(...ns)):0]}
if(nm=='INDEX'){let t=TB(a[0]),r=na(1),c=a.length>2?na(2):1;if(a.length<3&&t[1]==1&&t[0]>1){c=r;r=1}if(r<1||c<1)return ER('#VALUE!');if(r>t[1]||c>t[0])return ER('#REF!');return val(KY(t[2]+c-1,t[3]+r-1))}
if(nm=='VLOOKUP'||nm=='MATCH'){let v=TH(ev(a[0]));if(v[0]=='z')return ER('#N/A');let[w,h,c0,r0]=TB(a[1]);
if(nm=='VLOOKUP'){let cn=na(2),ap=a.length>3?BO(TH(ev(a[3]))):true;if(cn<1)return ER('#VALUE!');if(cn>w)return ER('#REF!');let p=LK(v,RC(['g',c0,r0,c0,r0+h-1]),ap?1:0);if(p<0)return ER('#N/A');return val(KY(c0+cn-1,r0+p))}
let m=a.length>2?na(2):1,ty=m<0?-1:m>0?1:0;if(h>1&&w>1)return ER('#N/A');let p=LK(v,RC(a[1]),ty);return p<0?ER('#N/A'):['n',p+1]}
if(nm=='LEFT'||nm=='RIGHT'){let s=TX(TH(ev(a[0]))),n=a.length>1?na(1):1;if(n<0)return ER('#VALUE!');return['s',nm=='LEFT'?s.slice(0,n):s.slice(Math.max(0,s.length-n))]}
if(nm=='LEN')return['n',TX(TH(ev(a[0]))).length];
if(nm=='DATE'){let y=na(0),m=na(1),d=na(2);if(y<1900||y>9999)return ER('#NUM!');let s=(Date.UTC(y,m-1,d)-EP)/864e5;if(!(s>=61&&s<=2958465))return ER('#NUM!');return['n',s]}
if('YEAR,MONTH,DAY'.includes(nm)){let m=na(0);if(!(m>=61&&m<=2958465))return ER('#NUM!');let dt=new Date(EP+m*864e5);return['n',nm=='YEAR'?dt.getUTCFullYear():nm=='MONTH'?dt.getUTCMonth()+1:dt.getUTCDate()]}
return ER('#VALUE!')};
const fn=x=>{try{return fd(x)}catch(e){if(e&&e[0]=='e')return e;throw e}};
const ev=x=>x[0]=='r'?val(KY(x[1],x[2])):x[0]=='g'?ER('#VALUE!'):x[0]=='p'?pu(x,1):x[0]=='u'?pu(x,2):x[0]=='o'?bn(x):x[0]=='c'?fn(x):x;
const fmt=v=>v[0]=='n'?''+v[1]:v[0]=='s'?JSON.stringify(v[1]):v[0]=='b'?v[1]?'TRUE':'FALSE':v[0]=='e'?v[1]:'0';
return ord.map(k=>k+'\t'+fmt(val(k))+'\n').join('')};
for(let id of F.readdirSync(I).sort()){let d=O+'/'+id;F.mkdirSync(d,{recursive:true});F.writeFileSync(d+'/values.txt',solve(F.readFileSync(I+'/'+id+'/workbook.txt','utf8').split('\n')))}
