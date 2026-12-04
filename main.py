import json,os,sys,urllib.request as u,urllib.error as e
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
def P(p,b):
 q=u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(q) as r:return json.load(r)
 except e.HTTPError as x:sys.exit(f"{p}: HTTP {x.code}")
def ix(f,r):return r*4+(f-(r&1))//2
def nm(i):
 r=i//4;return F[2*(i%4)+(r&1)]+str(r+1)
ST=[[] for _ in range(32)];JM=[[] for _ in range(32)];MD={}
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1)
 for dr,df in ((1,-1),(1,1),(-1,-1),(-1,1)):
  r2,f2=r+dr,f+df
  if 0<=r2<8 and 0<=f2<8 and (r2+f2)%2==0:
   j=ix(f2,r2);ST[i].append((j,dr))
   r3,f3=r+2*dr,f+2*df
   if 0<=r3<8 and 0<=f3<8 and (r3+f3)%2==0:
    k=ix(f3,r3);JM[i].append((k,j,dr));MD[(i,k)]=j
MIR=[ix(2*(i%4)+((i//4)&1),7-(i//4)) for i in range(32)]
PM=[0]*32;PK=[0]*32
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1)
 PM[i]=[0,3,6,10,15,21,30,0][r]+(3 if 2<=f<=5 else -2)+(6 if r==0 else 0)
 PK[i]=6-int(abs(f-3.5)+abs(r-3.5))
PS=[PM,PK]
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;v=(100 if abs(p)==1 else 130)+PS[abs(p)-1][i if p>0 else MIR[i]];t+=v if p>0 else -v
 if n<=12:t+=t*(12-n)//16
 return t*s+8
def jumps(b,s,i,p):
 o=[]
 for d,m,dr in JM[i]:
  if abs(p)==1 and dr!=s:continue
  if b[m]*s<0 and b[d]==0:
   c=b[m];b[m]=0;b[i]=0;b[d]=p
   if abs(p)==1 and d//4==(7 if s>0 else 0):o.append([i,d])
   else:
    q=jumps(b,s,d,p);o+=[[i]+x for x in q] if q else [[i,d]]
   b[d]=0;b[m]=c;b[i]=p
 return o
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:c+=jumps(b,s,i,p)
 if c:return [tuple(x) for x in c]
 o=[]
 for i,p in enumerate(b):
  if p*s<=0:continue
  for d,dr in ST[i]:
   if abs(p)==1 and dr!=s:continue
   if b[d]==0:o.append((i,d))
 return o
def do(b,mv,s):
 n=b[:];p=n[mv[0]];n[mv[0]]=0
 for a,c in zip(mv,mv[1:]):
  if abs(c//4-a//4)==2:n[MD[(a,c)]]=0
 if abs(p)==1 and mv[-1]//4==(7 if s>0 else 0):p*=2
 n[mv[-1]]=p;return n
TT={};ND=[0];LIM=20000;KI=[0]*16
class BO(Exception):pass
def qs(b,s,a,be):
 v=ev(b,s)
 if v>=be:return be
 if v>a:a=v
 ms=gen(b,s)
 if ms and abs(ms[0][1]//4-ms[0][0]//4)==2:
  for mv in ms:
   sc=-qs(do(b,mv,s),-s,-be,-a)
   if sc>a:a=sc
   if a>=be:break
 return a
def sr(b,s,d,a,be,pl):
 ND[0]+=1
 if ND[0]>LIM:raise BO
 k=(tuple(b),s);z=TT.get(k)
 if z and z[0]>=d:
  _,sc,fl,bm=z
  if fl==0:return sc
  if fl==1:a=max(a,sc)
  else:be=min(be,sc)
  if a>=be:return sc
 if d<=0:return qs(b,s,a,be)
 ms=gen(b,s)
 if not ms:return -10000+pl
 if z and z[3] in ms:ms.remove(z[3]);ms=[z[3]]+ms
 k=KI[pl]
 if k and k in ms:ms.remove(k);ms=[k]+ms
 oa=a;bs=-10**9;bm=None
 for mv in ms:
  sc=-sr(do(b,mv,s),-s,d-1,-be,-a,pl+1)
  if sc>bs:bs=sc;bm=mv
  if bs>a:a=bs
  if a>=be:break
 if a>=be and len(mv)==2 and abs(mv[1]//4-mv[0]//4)==1:KI[pl]=mv
 TT[k]=(d,bs,2 if bs<=oa else (1 if bs>=be else 0),bm)
 return bs
def choose(pos,legal):
 b=[0]*32;t=pos.split()
 for i,ch in enumerate(t[0]):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 s=1 if t[1]=='b' else -1
 rms=[]
 for m in legal:
  q=[m[i:i+2] for i in range(0,len(m),2)]
  rms.append(tuple(ix(ord(x[0])-97,int(x[1])-1) for x in q))
 rms.sort(key=lambda mv:(-(1 if abs(mv[1]//4-mv[0]//4)==2 else 0),-(1 if abs(b[mv[0]])==1 and mv[-1]//4==(7 if s>0 else 0) else 0)))
 ND[0]=0;best=rms[0]
 for d in range(2,13):
  try:
   bs=-10**9;bm=None;a=-10**9
   for mv in rms:
    sc=-sr(do(b,mv,s),-s,d-1,-10**9,-a,1)
    if sc>bs:bs=sc;bm=mv
    if bs>a:a=bs
   best=bm;rms.remove(bm);rms.insert(0,bm)
  except BO:break
 return "".join(nm(i) for i in best)
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=P("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
