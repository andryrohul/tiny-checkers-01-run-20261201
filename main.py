import json,os,sys,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
S=[]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 S.append(tuple((r+dr)*4+(f+df)//2 if 0<=r+dr<8 and 0<=f+df<8 else-1 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1))))
A=[];C=[]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);g=3 if 2<=f<=5 else 0
 A.append(100+5*r+g+(6 if r==0 else 0))
 C.append(150+(4 if g and 2<=r<=5 else 0))
D=[A[31-i]for i in range(32)]
b=[0]*32;NC=[0];N=[0];LIM=[22000];TT={}
KL=[[0,0] for _ in range(32)];HI=[[0]*32 for _ in range(32)]
class X(Exception):pass
def ev(sd):
 s=0
 for i,p in enumerate(b):
  if p==1:s+=A[i]
  elif p==2:s+=C[i]
  elif p==-1:s-=D[i]
  elif p==-2:s-=C[i]
 v=s*sd;n=NC[0]*2
 return v-n*(v>0)+n*(v<0)
def jp(s,pc,pa,o):
 a=0
 for d in range(4):
  if pc==1 and d>1:continue
  if pc==-1 and d<2:continue
  m=S[s][d];l=S[m][d] if m>=0 else -1
  if m>=0 and l>=0 and b[m]*pc<0 and b[l]==0:
   a=1;q=b[m];b[m]=0;b[s]=0;b[l]=pc;pa.append(l)
   if pc==1 and l>27 or pc==-1 and l<4:o.append(tuple(pa))
   else:jp(l,pc,pa,o)
   pa.pop();b[l]=0;b[s]=pc;b[m]=q
 if not a and len(pa)>1:o.append(tuple(pa))
def gen(sd):
 cp=[]
 for s,p in enumerate(b):
  if p*sd>0:jp(s,p,[s],cp)
 if cp:return cp,1
 o=[]
 for s,p in enumerate(b):
  if p*sd>0:
   for d in range(4):
    if p==1 and d>1:continue
    if p==-1 and d<2:continue
    t=S[s][d]
    if t>=0 and b[t]==0:o.append((s,t))
 return o,0
def make(pa):
 pc=b[pa[0]];b[pa[0]]=0;cp=[];n0=NC[0]
 for a,c in zip(pa,pa[1:]):
  if abs(a-c)>5:
   m=(a+c)//2+((a>>2)&1)
   cp.append((m,b[m]));b[m]=0
 NC[0]=0 if cp else NC[0]+1
 cr=(pc==1 and pa[-1]>27) or (pc==-1 and pa[-1]<4)
 b[pa[-1]]=2*pc if cr else pc
 return pc,cp,n0
def unmake(pa,pc,cp,n0):
 b[pa[-1]]=0;b[pa[0]]=pc;NC[0]=n0
 for m,v in cp:b[m]=v
def q(a,be,sd,pl):
 N[0]+=1
 if N[0]>LIM[0]:raise X
 if pl>12:return ev(sd)
 ms,cp=gen(sd)
 if not cp:
  st=ev(sd)
  return max(a,min(be,st))
 for mv in ms:
  pc,cap,n0=make(mv);v=-q(-be,-a,-sd,pl+1);unmake(mv,pc,cap,n0)
  if v>a:a=v
  if a>=be:break
 return a
def sr(d,a,be,sd,pl):
 N[0]+=1
 if N[0]>LIM[0]:raise X
 if NC[0]>=40:return 0
 if d<=0:return q(a,be,sd,0)
 k=(tuple(b),sd)
 t=TT.get(k) if NC[0]<35 else None
 if t and t[0]>=d:
  if t[2]==0:return t[1]
  if t[2]==1 and t[1]>a:a=t[1]
  if t[2]==2 and t[1]<be:be=t[1]
  if a>=be:return t[1]
 ms,cp=gen(sd)
 if not ms:return pl-9999
 if t and t[3] in ms:ms.remove(t[3]);ms.insert(0,t[3])
 if cp:ms.sort(key=len,reverse=1)
 else:
  ms.sort(key=lambda m:-HI[m[0]][m[-1]])
  for kl in KL[pl]:
   if kl in ms:ms.remove(kl);ms.insert(0,kl)
 bv=-10**9;bm=ms[0];ao=a
 for mv in ms:
  pc,cap,n0=make(mv);v=-sr(d-1,-be,-a,-sd,pl+1);unmake(mv,pc,cap,n0)
  if v>bv:bv=v;bm=mv
  if v>a:a=v
  if a>=be:
   if not cp:
    if KL[pl][0]!=mv:KL[pl][1]=KL[pl][0];KL[pl][0]=mv
    HI[mv[0]][mv[-1]]+=d*d
   break
 fl=2 if bv<=ao else 1 if bv>=be else 0
 if NC[0]<35 and len(TT)<99999:TT[k]=(d,bv,fl,bm)
 return bv
def nm(pa):
 return "".join(F[(i&3)*2+((i>>2)&1)]+str((i>>2)+1) for i in pa)
def choose(pos,legal):
 p=pos.split();mp={".":0,"b":1,"B":2,"w":-1,"W":-2}
 for i,c in enumerate(p[0]):b[i]=mp[c]
 sd=1 if p[1]=="b" else -1;NC[0]=int(p[2])
 ms,cp=gen(sd)
 if len(ms)==1:return nm(ms[0])
 N[0]=0;best=ms[0]
 try:
  for d in range(1,13):
   bv=-10**9;bb=best
   for mv in ms:
    pc,cap,n0=make(mv);v=-sr(d-1,-10**9,-bv,-sd,1);unmake(mv,pc,cap,n0)
    if v>bv:bv=v;bb=mv
   best=bb
 except X:pass
 s=nm(best)
 return s if s in legal else legal[0]
def post(p,body):
 r=u.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return json.load(x)
 except Exception:return None
while True:
 g=post("/game",{})
 if not g or g["status"]=="done":break
 while g["status"]=="your_move":
  mv=choose(g["position"],g["legal_moves"])
  h=post("/move",{"game":g["game"],"move":mv})
  if not h:
   h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if not h:
   post("/resign",{"game":g["game"]});break
  g=h
