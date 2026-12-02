import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
import{join}from'node:path';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const E=c=>({e:c}),err=v=>v&&v.e,fl=Math.floor;
const TK=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const at=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function parse(s){
  const t=[];let m;TK.lastIndex=0;
  while(TK.lastIndex<s.length&&(m=TK.exec(s)))t.push(m);
  let i=0;
  const op=v=>t[i]&&t[i][5]===v;
  const bin=(n,o)=>()=>{let a=n();while(t[i]&&o.includes(t[i][5]))a=['b',t[i++][5],a,n()];return a};
  const prim=()=>{
    const x=t[i++];
    if(x[1])return['l',+x[1]];
    if(x[2])return['l',x[2].slice(1,-1).replaceAll('""','"')];
    if(x[3]){const[p,q=p]=x[3].replaceAll('$','').split(':').map(at);return['g',{c1:Math.min(p[0],q[0]),r1:Math.min(p[1],q[1]),c2:Math.max(p[0],q[0]),r2:Math.max(p[1],q[1])},p===q];}
    if(x[4]){const w=x[4].toUpperCase(),a=[];
      if(!op('('))return w==='TRUE'?['l',true]:w==='FALSE'?['l',false]:['n',w];
      for(i++;!op(')');op(',')&&i++)a.push(cmp());i++;return['f',w,a];}
    const e=cmp();i++;return e;
  };
  const un=()=>op('-')||op('+')?['u',t[i++][5],un()]:prim();
  const pc=()=>{let a=un();while(op('%'))i++,a=['p',a];return a};
  const cmp=bin(bin(bin(bin(bin(pc,['^']),['*','/']),['+','-']),['&']),['=','<>','<','>','<=','>=']);
  return cmp();
}
const days=(y,m,d)=>{y-=m<=2?1:0;const e=fl(y/400),o=y-e*400;return e*146097+o*365+fl(o/4)-fl(o/100)+fl((153*(m+(m>2?-3:9))+2)/5)+d-1-719468};
const civil=z=>{z+=719468;const e=fl(z/146097),d=z-e*146097,o=fl((d-fl(d/1460)+fl(d/36524)-fl(d/146096))/365),y=d-(365*o+fl(o/4)-fl(o/100)),p=fl((5*y+2)/153),m=p+(p<10?3:-9);return[o+e*400+(m<=2?1:0),m,y-fl((153*p+2)/5)+1]};
const EP=days(1899,12,30);
let cells,circ;
const NT=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const toNum=v=>{
  if(typeof v==='number')return v;
  if(v===null)return 0;
  if(err(v))return v;
  if(typeof v==='boolean')return v?1:0;
  const m=NT.exec(v);
  return m?+m[1]/(m[2]?100:1):E('#VALUE!');
};
const toText=v=>{
  if(typeof v==='string')return v;
  if(v===null)return'';
  if(err(v))return v;
  if(typeof v==='boolean')return v?'TRUE':'FALSE';
  return v===0?'0':String(Number(v.toPrecision(15)));
};
const toBool=v=>{
  if(typeof v==='boolean')return v;
  if(err(v))return v;
  if(v===null)return false;
  if(typeof v==='number')return v!==0;
  const u=v.toUpperCase();
  return u==='TRUE'?true:u==='FALSE'?false:E('#VALUE!');
};
const rank=v=>typeof v==='number'?0:typeof v==='string'?1:2;
const order=(a,b)=>{
  if(a===null||b===null){
    if(a===null&&b===null)return 0;
    if(a===null)a=typeof b==='number'?0:typeof b==='string'?'':false;
    else b=typeof a==='number'?0:typeof a==='string'?'':false;
  }
  const x=rank(a),y=rank(b);
  if(x!==y)return x<y?-1:1;
  if(x===1){const p=a.toLowerCase(),q=b.toLowerCase();return p<q?-1:p>q?1:0;}
  const p=Number(a),q=Number(b);
  return p<q?-1:p>q?1:0;
};
const fin=x=>Number.isFinite(x)?x:E('#NUM!');
function bin(op,a,b){
  if(op==='&'){const s=toText(a);if(err(s))return s;const t=toText(b);return err(t)?t:s+t;}
  if(op==='='||op==='<>'||op==='<'||op==='>'||op==='<='||op==='>='){
    if(err(a))return a;if(err(b))return b;
    const o=order(a,b);
    return op==='='?o===0:op==='<>'?o!==0:op==='<'?o<0:op==='>'?o>0:op==='<='?o<=0:o>=0;
  }
  const x=toNum(a);if(err(x))return x;
  const y=toNum(b);if(err(y))return y;
  if(op==='+')return fin(x+y);
  if(op==='-')return fin(x-y);
  if(op==='*')return fin(x*y);
  if(op==='/')return y===0?E('#DIV/0!'):fin(x/y);
  if(x===0&&y===0)return E('#NUM!');
  if(x===0&&y<0)return E('#DIV/0!');
  const p=Math.pow(x,y);
  return Number.isNaN(p)?E('#NUM!'):fin(p);
}
const rectOf=n=>n[0]==='g'?n[1]:null;
const get=(c,r)=>{
  const x=cells.get(r*32+c);
  if(!x)return null;
  if(!x.a)return x.v;
  if(circ.has(x))return E('#CIRC!');
  if(x.v===undefined)x.v=res(ev(x.a));
  return x.v;
};
const res=v=>v===null?0:v===undefined?E('#VALUE!'):v;
const cellsOf=q=>{const o=[];for(let r=q.r1;r<=q.r2;r++)for(let c=q.c1;c<=q.c2;c++)o.push(get(c,r));return o;};
const whole=v=>err(v)?v:Math.trunc(v);
const nums=a=>{
  const o=[];
  for(const x of a){
    const q=rectOf(x);
    if(q){for(const v of cellsOf(q)){if(err(v))return v;if(typeof v==='number')o.push(v);}}
    else{const v=toNum(ev(x));if(err(v))return v;o.push(v);}
  }
  return o;
};
const sameT=(a,b)=>a!==null&&b!==null&&!err(a)&&!err(b)&&rank(a)===rank(b);
const lookup=(v,l,t)=>{
  let f=-1;
  for(let k=0;k<l.length;k++){
    const x=l[k];
    if(!sameT(x,v))continue;
    const o=order(x,v);
    if(t===0){if(o===0)return k;}
    else if(t===1?o<=0:o>=0)f=k;
    else break;
  }
  return f;
};
function side(a,left){
  if(a.length<1||a.length>2)return E('#VALUE!');
  const t=toText(ev(a[0]));if(err(t))return t;
  const n=a.length===2?whole(toNum(ev(a[1]))):1;if(err(n))return n;
  if(n<0)return E('#VALUE!');
  return left?t.slice(0,n):n===0?'':t.slice(-n);
}
function part(a,k){
  if(a.length!==1)return E('#VALUE!');
  let n=toNum(ev(a[0]));if(err(n))return n;
  n=fl(n);
  if(n<61||n>2958465)return E('#NUM!');
  return civil(n+EP)[k];
}
const FN={
  SUM:a=>{const x=nums(a);return err(x)?x:fin(x.reduce((s,y)=>s+y,0));},
  AVERAGE:a=>{const x=nums(a);if(err(x))return x;if(!x.length)return E('#DIV/0!');return fin(x.reduce((s,y)=>s+y,0)/x.length);},
  MIN:a=>{const x=nums(a);if(err(x))return x;let m=x.length?x[0]:0;for(const y of x)if(y<m)m=y;return m;},
  MAX:a=>{const x=nums(a);if(err(x))return x;let m=x.length?x[0]:0;for(const y of x)if(y>m)m=y;return m;},
  COUNT:a=>{let n=0;for(const x of a){const q=rectOf(x);if(q){for(const v of cellsOf(q))if(typeof v==='number')n++;continue;}const v=ev(x);if(typeof v==='number')n++;else if(typeof v==='boolean'||(typeof v==='string'&&!err(toNum(v))))n++;}return n;},
  IF:a=>{
    if(a.length<2||a.length>3)return E('#VALUE!');
    const c=toBool(ev(a[0]));if(err(c))return c;
    return c?ev(a[1]):a.length===3?ev(a[2]):false;
  },
  VLOOKUP:a=>{
    if(a.length<3||a.length>4)return E('#VALUE!');
    const v=ev(a[0]);if(err(v))return v;if(v===null)return E('#N/A');
    const q=rectOf(a[1]);if(!q)return E('#VALUE!');
    const col=whole(toNum(ev(a[2])));if(err(col))return col;
    const ap=a.length===4?toBool(ev(a[3])):true;if(err(ap))return ap;
    if(col<1)return E('#VALUE!');
    if(col>q.c2-q.c1+1)return E('#REF!');
    const k=lookup(v,cellsOf({c1:q.c1,r1:q.r1,c2:q.c1,r2:q.r2}),ap?1:0);
    return k<0?E('#N/A'):get(q.c1+col-1,q.r1+k);
  },
  INDEX:a=>{
    if(a.length<2||a.length>3)return E('#VALUE!');
    const q=rectOf(a[0]);if(!q)return E('#VALUE!');
    let r=whole(toNum(ev(a[1])));if(err(r))return r;
    let c=1;
    if(a.length===3){c=whole(toNum(ev(a[2])));if(err(c))return c;}
    else if(q.r1===q.r2&&q.c2>q.c1){c=r;r=1;}
    if(r<1||c<1)return E('#VALUE!');
    if(r>q.r2-q.r1+1||c>q.c2-q.c1+1)return E('#REF!');
    return get(q.c1+c-1,q.r1+r-1);
  },
  MATCH:a=>{
    if(a.length<2||a.length>3)return E('#VALUE!');
    const v=ev(a[0]);if(err(v))return v;if(v===null)return E('#N/A');
    const q=rectOf(a[1]);if(!q)return E('#VALUE!');
    let t=1;
    if(a.length===3){t=whole(toNum(ev(a[2])));if(err(t))return t;t=Math.sign(t);}
    if(q.r1!==q.r2&&q.c1!==q.c2)return E('#N/A');
    const k=lookup(v,cellsOf(q),t);
    return k<0?E('#N/A'):k+1;
  },
  CONCAT:a=>{let s='';for(const x of a){const q=rectOf(x);for(const v of q?cellsOf(q):[ev(x)]){const t=toText(v);if(err(t))return t;s+=t;}}return s;},
  LEFT:a=>side(a,1),
  RIGHT:a=>side(a,0),
  LEN:a=>{if(a.length!==1)return E('#VALUE!');const t=toText(ev(a[0]));return err(t)?t:t.length;},
  DATE:a=>{
    if(a.length!==3)return E('#VALUE!');
    const p=[];
    for(const x of a){const v=whole(toNum(ev(x)));if(err(v))return v;p.push(v);}
    const[y,m,d]=p;
    if(y<1900||y>9999)return E('#NUM!');
    const mo=y*12+(m-1),yy=fl(mo/12),s=days(yy,mo-yy*12+1,1)+(d-1)-EP;
    return s<61||s>2958465?E('#NUM!'):s;
  },
  YEAR:a=>part(a,0),MONTH:a=>part(a,1),DAY:a=>part(a,2),
};
function ev(n){
  const k=n[0];
  if(k==='l')return n[1];
  if(k==='n')return E('#NAME?');
  if(k==='g')return n[2]?get(n[1].c1,n[1].r1):E('#VALUE!');
  if(k==='u'){const v=ev(n[2]);if(n[1]==='+')return v;const x=toNum(v);return err(x)?x:x===0?0:-x;}
  if(k==='p'){const x=toNum(ev(n[1]));return err(x)?x:x/100;}
  if(k==='f'){const F=FN[n[1]];return F?F(n[2]):E('#NAME?');}
  return bin(n[1],ev(n[2]),ev(n[3]));
}
const walk=(n,f)=>{
  const k=n[0];
  if(k==='g')f(n);
  else if(k==='b'){walk(n[2],f);walk(n[3],f);}
  else if(k==='u')walk(n[2],f);
  else if(k==='p')walk(n[1],f);
  else if(k==='f')for(const a of n[2])walk(a,f);
};
const fmt=v=>err(v)?v.e:typeof v==='boolean'?(v?'TRUE':'FALSE'):typeof v==='string'?JSON.stringify(v):v===null?'0':String(v);
function workbook(text){
  cells=new Map();circ=new Set();
  const order=[];
  for(const line of text.split('\n')){
    if(!line)continue;
    const tab=line.indexOf('\t'),ref=line.slice(0,tab),s=line.slice(tab+1),[c,r]=at(ref),x={c,r};
    if(s[0]==='='){x.a=parse(s.slice(1));order.push(ref);}
    else x.v=s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
    cells.set(r*32+c,x);
  }
  const forms=[...cells.values()].filter(x=>x.a);
  const ix=new Map(forms.map((f,i)=>[f,i]));
  const dep=forms.map(f=>{
    const s=new Set();
    walk(f.a,n=>{
      const q=n[1];
      for(let r=q.r1;r<=q.r2;r++)for(let c=q.c1;c<=q.c2;c++){
        const g=cells.get(r*32+c);
        if(g&&g.a)s.add(ix.get(g));
      }
    });
    return[...s];
  });
  const N=forms.length,ix2=new Array(N).fill(-1),lo=new Array(N),st=[],on=new Array(N).fill(false);
  let k=0;
  const visit=v=>{
    ix2[v]=lo[v]=k++;st.push(v);on[v]=true;
    for(const w of dep[v]){
      if(ix2[w]<0){visit(w);lo[v]=Math.min(lo[v],lo[w]);}
      else if(on[w])lo[v]=Math.min(lo[v],ix2[w]);
    }
    if(lo[v]===ix2[v]){
      const comp=[];let w;
      do{w=st.pop();on[w]=false;comp.push(w);}while(w!==v);
      if(comp.length>1||dep[v].includes(v))for(const x of comp)circ.add(forms[x]);
    }
  };
  for(let v=0;v<N;v++)if(ix2[v]<0)visit(v);
  return order.map(ref=>{const[c,r]=at(ref);return ref+'\t'+fmt(get(c,r))+'\n';}).join('');
}
for(const id of readdirSync(I).sort()){
  mkdirSync(join(O,id),{recursive:true});
  writeFileSync(join(O,id,'values.txt'),workbook(readFileSync(join(I,id,'workbook.txt'),'utf8')));
}
