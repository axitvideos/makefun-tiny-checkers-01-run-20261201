import json,os,sys,urllib.request as u
U=os.getenv("MAKEFUN_ENV_URL") or sys.exit("no env")
G=((1,-1),(1,1),(-1,-1),(-1,1))
S=[[-1]*4 for _ in range(32)];J=[[-1]*4 for _ in range(32)]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2
 for d in range(4):
  a,b=G[d];x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[i][d]=x*4+(y-x%2)//2
  x,y=r+2*a,f+2*b
  if 0<=x<8 and 0<=y<8:J[i][d]=x*4+(y-x%2)//2
P=[0]*32;Q=[0]*32
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;v=[0,0,2,4,7,11,16,0][r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6)else 4 if f==4 else 0
 P[i]=v;Q[i]=3*(min(f,7-f)+min(r,7-r))-6
V=((),tuple(100+x for x in P),tuple(160+x for x in Q),tuple(-100-a for a in P[::-1]),tuple(-160-a for a in Q[::-1]))
R=(0,1,2,3);D=((0,1),R,(2,3),R);C=(0,0,0,1,1);L=[[0,0] for _ in range(64)];T={};N=0;B=9000
class E(Exception):pass
def tx(m):return "".join("abcdefgh"[(s%4)*2+(s//4)%2]+str(s//4+1) for s in m[0])
def ev(b):return sum(V[p][i] for i,p in enumerate(b) if p)
def jp(b,i,p,pa,ca,ou,sd):
 a=0
 for d in D[p-1]:
  l=J[i][d]
  if l<0 or b[l]:continue
  m=S[i][d];q=b[m]
  if not q or C[q]==sd:continue
  a=1;b[m]=0;b[i]=0;b[l]=p;pa.append(l);ca.append(m)
  if(p==1 and l>=28)or(p==3 and l<4):ou.append((tuple(pa),tuple(ca),1))
  else:jp(b,l,p,pa,ca,ou,sd)
  pa.pop();ca.pop();b[m]=q;b[l]=0;b[i]=p
 if not a and ca:ou.append((tuple(pa),tuple(ca),0))
def cp(b,sd):
 o=[]
 for i,p in enumerate(b):
  if p and C[p]==sd:jp(b,i,p,[i],[],o,sd)
 return o
def gn(b,sd):
 c=cp(b,sd)
 if c:return c
 o=[]
 for i,p in enumerate(b):
  if not p or C[p]!=sd:continue
  for d in D[p-1]:
   t=S[i][d]
   if t>=0 and not b[t]:o.append(((i,t),(),(p==1 and t>=28)or(p==3 and t<4)))
 return o
def do(b,m):
 p=b[m[0][0]];t=[b[c] for c in m[1]]
 for c in m[1]:b[c]=0
 b[m[0][0]]=0;b[m[0][-1]]=p+1 if m[2] else p
 return t
def un(b,m,t):
 p=b[m[0][-1]];b[m[0][-1]]=0;b[m[0][0]]=p-1 if m[2] else p
 for c,x in zip(m[1],t):b[c]=x
def qs(b,sd,al,be,q,pl):
 global N;N+=1
 if N>B:raise E
 if q>=40 or pl>24:return 0 if q>=40 else ev(b) if not sd else -ev(b)
 c=gn(b,sd)
 if not c:return -99999+pl
 if not c[0][1]:
  s=ev(b);return s if not sd else -s
 s=ev(b)
 if sd:s=-s
 if s>=be:return be
 if s>al:al=s
 for m in c:
  t=do(b,m);v=-qs(b,sd^1,-be,-al,0,pl+1);un(b,m,t)
  if v>al:al=v
  if al>=be:return be
 return al
def sr(b,sd,dp,al,be,q,pl):
 global N;N+=1
 if N>B:raise E
 if q>=40:return 0
 k=(bytes(b),sd,q);e=T.get(k)
 if e and e[0]>=dp:
  s,fl=e[1],e[2]
  if fl==0:return s
  if fl==1 and s>=be:return s
  if fl==2 and s<=al:return s
 if dp<=0:return qs(b,sd,al,be,q,pl)
 ms=gn(b,sd)
 if not ms:return -99999+pl
 bt=None;bv=-10**9;a=al
 if e and e[3] in ms:ms.remove(e[3]);ms.insert(0,e[3])
 for x in L[pl]:
  if x and x in ms:ms.remove(x);ms.insert(0,x)
 for m in ms:
  t=do(b,m);v=-sr(b,sd^1,dp-1,-be,-a,0 if m[1] else q+1,pl+1);un(b,m,t)
  if v>bv:bv=v;bt=m
  if bv>a:a=bv
  if a>=be:
   if abs(bv)<90000:T[k]=(dp,bv,1,bt)
   if not m[1]:L[pl][1]=L[pl][0];L[pl][0]=m
   return be
 if abs(bv)<90000:T[k]=(dp,bv,2 if bv<=al else 0,bt)
 return bv
def ch(po,lg):
 global N,B
 if len(T)>250000:T.clear()
 sq,sd,q=po.split();q=int(q);b=[0]*32
 for i,c in enumerate(sq):b[i]=".bBwW".find(c)
 sd=0 if sd=="b" else 1;ms=gn(b,sd)
 if len(ms)==1:return tx(ms[0])
 B=8000+max(0,24-sum(map(bool,b)))*800;bt=ms[0]
 for d in range(1,13):
  N=0
  try:
   v=-10**9;bm=None;ms.sort(key=lambda m:(-len(m[1]),m[2]))
   if bt in ms:ms.remove(bt);ms.insert(0,bt)
   for m in ms:
    t=do(b,m);s=-sr(b,sd^1,d-1,-10**9,10**9,0 if m[1] else q+1,1);un(b,m,t)
    if s>v:v=s;bm=m
   bt=bm
  except E:break
 t=tx(bt)
 return t if t in lg else lg[0] if lg else t
def pt(p,bo):
 try:
  with u.urlopen(u.Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})) as x:return json.load(x)
 except u.HTTPError as e:sys.exit(f"{p}: HTTP {e.code}")
while 1:
 g=pt("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":g=pt("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
print("done",g.get('wins'),g.get('draws'),g.get('losses'),file=sys.stderr)
