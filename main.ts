import fs from 'node:fs'
const [V,D,N,R,A,U,C]='#VALUE! #DIV/0! #NUM! #REF! #N/A #NAME? #CIRC!'.split(' ').map(Symbol.for)
const fail=e=>{throw e}, check=x=>typeof x=='symbol'?fail(x):x
function safe(f){try{return f()}catch(e){if(typeof e!='symbol')throw e;return e}}
const str=x=>typeof x=='string', isNum=x=>typeof x=='number'
function num(x){
 check(x)
 if(!str(x))return +x
 let m=/^([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:e[+-]?\d+)?)\s*(%?)$/i.exec(x.trim())
 return m?+m[1]/(m[2]?100:1):fail(V)
}
const upper=x=>String(x).toUpperCase()
const txt=x=>isNum(check(x))?String(+x.toPrecision(15)):str(x)?x:x==null?'':upper(x)
const bool=x=>str(x)?upper(x)=='TRUE'||(upper(x)=='FALSE'?false:fail(V)):check(x)!=0&&x!=null
const finite=x=>Number.isFinite(x)?x:fail(N)
function cmp(x,y){
 const zero=v=>str(v)?'':typeof v=='boolean'?false:0, rank=v=>isNum(v)?1:str(v)?2:3
 x??=zero(y);y??=zero(x)
 if(typeof x!=typeof y)return Math.sign(rank(x)-rank(y))
 if(str(x)){x=x.toLowerCase();y=y.toLowerCase()}
 return +(x>y)-(x<y)
}
const ops='= <> < > <= >= & + - * / ^ %'.split(' ')
function bin(op,a,b){
 if(op<6){let c=cmp(check(a),check(b));return [c==0,c!=0,c<0,c>0,c<=0,c>=0][op]}
 if(op==6)return txt(a)+txt(b)
 a=num(a);b=num(b)
 if(op==10&&b==0||op==11&&a==0&&b<0)fail(D)
 if(op==11&&a==0&&b==0)fail(N)
 return finite(op==7?a+b:op==8?a-b:op==9?a*b:op==10?a/b:a**b)
}
const {floor,min,abs}=Math
const id=s=>32*s.slice(1)+s.charCodeAt(0)-65
function book(src){
 let vals=[],forms=[],order=[],seq=0,stack=[]
 const read=k=>check(vals[k]??=forms[k]?safe(forms[k].run)??0:null)
 function parse(src,refs){
  let ts=src.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|\$?[a-zA-Z_][\w.$]*|[<>]=|<>|\S/g),i=0
  function expr(p=0){
   let t=ts[i++],f
   if(t=='('){f=expr();i++}
   else if(t=='+'||t=='-'){let a=expr(7);f=()=>t=='+'?a():0-num(a())}
   else if(ts[i]=='('){
    i++;let args=[]
    if(ts[i]!=')'){do{args.push(expr())}while(ts[i++]==',')}else i++
    f=()=>call(upper(t),args)
   }else if(/^\$?[A-Z]\$?[1-9]\d{0,2}$/.test(t)){
    let cell=s=>id(s.replaceAll('$','')),a=cell(t),range=ts[i]==':',b=range?(i++,cell(ts[i++])):a
    let base=min(a>>5,b>>5)*32+min(a%32,b%32)
    f=()=>range?fail(V):read(a)
    refs.push(f.q=[base,abs(a%32-b%32)+1,abs((a>>5)-(b>>5))+1])
   }else{
    let v=t[0]=='"'?t.slice(1,-1).replaceAll('""','"'):/^\d/.test(t)?+t:/^(true|false)$/i.test(t)?bool(t):U
    f=()=>check(v)
   }
   for(;;){
    let op=ops.indexOf(ts[i]),level=op<0?-1:op<6?1:op<7?2:op<9?3:op<11?4:op-6
    if(level<p)break
    i++;let a=f
    if(op==12)f=()=>num(a())/100
    else{let b=expr(level+1);f=()=>bin(op,safe(a),safe(b))}
   }
   return f
  }
  return expr()
 }
 const cells=([k,w,h])=>Array.from({length:w*h},(_,i)=>safe(()=>read(k+32*floor(i/w)+i%w)))
 function call(fn,args){
  let l=args.length,[a,b,c,d]=args
  let ar=(lo,hi=lo)=>{if(l<lo||l>hi)fail(V)},int=f=>Math.trunc(num(f())),rect=f=>f.q||fail(V)
  if(['SUM','AVERAGE','MIN','MAX','COUNT','CONCAT'].includes(fn)){
   let sum=0,n=0,best,s=''
   for(let f of args)for(let x of f.q?cells(f.q):[safe(f)]){
    if(fn=='COUNT'){if(f.q?isNum(x):x!=null&&isNum(safe(()=>num(x))))n++;continue}
    check(x)
    if(fn=='CONCAT'){s+=txt(x);continue}
    if(f.q&&!isNum(x))continue
    x=num(x);if(!n||(fn=='MIN'?x<best:x>best))best=x
    sum+=x;n++
   }
   return fn=='COUNT'?n:fn=='CONCAT'?s:fn=='SUM'?finite(sum):fn=='AVERAGE'?n?finite(sum/n):fail(D):best??0
  }
  if(fn=='IF'){ar(2,3);return bool(a())?b():c?c():false}
  if(['LEFT','RIGHT','LEN'].includes(fn)){
   ar(1,fn=='LEN'?1:2);let s=txt(a()),n=b?int(b):1
   if(n<0)fail(V)
   return fn=='LEN'?s.length:fn=='LEFT'?s.slice(0,n):n==0?'':s.slice(-n)
  }
  if(fn=='INDEX'){
   ar(2,3);let [k,w,h]=rect(a),r=int(b),j=c?int(c):1
   if(!c&&h==1&&w>1){j=r;r=1}
   if(r<1||j<1)fail(V)
   if(r>h||j>w)fail(R)
   return read(k+32*(r-1)+j-1)
  }
  if(fn=='MATCH'||fn=='VLOOKUP'){
   let v=fn=='VLOOKUP';ar(2+v,3+v)
   let x=a();if(x==null)fail(A)
   let [k,w,h]=rect(b),j=v?int(c):1,t=v?d?+bool(d()):1:c?Math.sign(int(c)):1
   if(j<1)fail(V)
   if(j>w)fail(R)
   if(!v&&w>1&&h>1)fail(A)
   let keys=cells([k,v?1:w,h]),hit=-1
   for(let i=0;i<keys.length;i++){
    let y=keys[i]
    if(typeof y!=typeof x)continue
    let o=cmp(y,x)
    if(t==0){if(o==0){hit=i;break}}
    else if((t==1?o:-o)<=0)hit=i
    else break
   }
   if(hit<0)fail(A)
   return v?read(k+32*hit+j-1):hit+1
  }
  let serial=x=>x<61||x>2958465?fail(N):x
  if(fn=='DATE'){
   ar(3);let y=int(a),m=int(b),day=int(c)
   if(y<1900||y>9999)fail(N)
   m=y*12+(m-1);y=floor(m/12);m=m-y*12+1
   y-=m<=2;let era=floor(y/400),u=y-400*era
   let days=365*u+floor(u/4)-floor(u/100)+floor((153*(m+(m>2?-3:9))+2)/5)
   return serial((146097*era+days-719468)+(day-1)+25569)
  }
  if(['YEAR','MONTH','DAY'].includes(fn)){
   ar(1);let z=new Date((serial(floor(num(a())))-25569)*86400000)
   return fn=='DAY'?z.getUTCDate():fn=='MONTH'?z.getUTCMonth()+1:z.getUTCFullYear()
  }
  fail(U)
 }
 for(let line of src.split('\n'))if(line){
  let tab=line.indexOf('\t'),name=line.slice(0,tab),k=id(name),s=line.slice(tab+1)
  if(s[0]=='='){
   let refs=[];order.push(forms[k]={refs,run:parse(s.slice(1),refs),k,name})
  }else vals[k]=s[0]=="'"?s.slice(1):s=='TRUE'||s=='FALSE'?bool(s):/^-?\d+(\.\d+)?$/.test(s)?+s:s
 }
 function visit(f){
  let low=f.idx=++seq
  stack.push(f)
  let deps=new Set
  for(let [k,w,h] of f.refs){
   if(w*h==1)deps.add(forms[k])
   else for(let g of order){let dx=g.k%32-k%32,dy=(g.k>>5)-(k>>5)
    if(dx>=0&&dx<w&&dy>=0&&dy<h)deps.add(g)}
  }
  for(let g of deps){
   if(!g)continue
   if(!g.idx)low=min(low,visit(g))
   else low=min(low,g.idx)
  }
  if(low==f.idx){let cycle=deps.has(f)||stack.at(-1)!=f,g
   do{g=stack.pop();g.idx=Infinity;if(cycle)vals[g.k]=C}while(g!=f)
  }
  return low
 }
 for(let f of order)if(!f.idx)visit(f)
 return order.map(f=>{let x=safe(()=>read(f.k))
  return f.name+'\t'+(x.description??(str(x)?JSON.stringify(x):isNum(x)?x:upper(x)))+'\n'
 }).join('')
}
const input=process.env.MAKEFUN_INPUT_DIR??'/input',output=process.env.MAKEFUN_OUTPUT_DIR??'/output'
for(let d of fs.readdirSync(input,{withFileTypes:true}))if(d.isDirectory()){
 let dir=output+'/'+d.name
 fs.mkdirSync(dir,{recursive:true})
 fs.writeFileSync(dir+'/values.txt',book(fs.readFileSync(input+'/'+d.name+'/workbook.txt','utf8')))
}
