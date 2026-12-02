import json as j,os,urllib.request as q,urllib.error as e
U=os.environ["MAKEFUN_ENV_URL"]
M=100000
ST=[];JU=[];NM=[];PM=[];PK=[];DR=[range(4),range(2),range(2,4)]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);a=[];b=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  r1=r+dr;f1=f+df;r2=r+2*dr;f2=f+2*df;a.append(r1*4+(f1>>1) if 0<=r1<8 and 0<=f1<8 else -1);b.append(r2*4+(f2>>1) if 0<=r2<8 and 0<=f2<8 else -1)
 ST.append(tuple(a));JU.append(tuple(b));NM.append(chr(97+f)+str(r+1));PM.append([0,0,2,4,7,11,16,0][r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(1 if not f%7 else 0)+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0));PK.append(3*(min(f,7-f)+min(r,7-r))-6)
T={};N=[0];L=[0];A=[0];KI=[[0]*2 for _ in range(64)]
def post(p,b):
 try:
  with q.urlopen(q.Request(U+p,data=j.dumps(b).encode())) as z:return j.load(z)
 except e.HTTPError:return{"status":"err"}
def J(f,s,g,oc,th,tk,ph,cr,mv,sd):
 an=0
 for d in DR[0 if g else 1+sd]:
  l=JU[s][d]
  if l<0 or oc>>l&1:continue
  m=ST[s][d]
  if not th>>m&1:continue
  an=1;t=tk|1<<m
  if not g and cr>>l&1:mv.append((f,l,ph+(l,),t,1))
  else:J(f,l,g,oc&~(1<<m),th&~(1<<m),t,ph+(l,),cr,mv,sd)
 if not an and tk:mv.append((f,s,ph,tk,0))
def G(B,W,K,sd):
 us=(B,W)[sd];th=(W,B)[sd];oc=B|W;cr=15<<28 if sd==0 else 15;mv=[];m=us
 while m:
  b=m&-m;m^=b;s=b.bit_length()-1;J(s,s,K>>s&1,oc&~b,th,0,(),cr,mv,sd)
 if mv:return mv
 m=us
 while m:
  b=m&-m;m^=b;s=b.bit_length()-1;g=K>>s&1
  for d in DR[0 if g else 1+sd]:
   t=ST[s][d]
   if t>=0 and not oc>>t&1:mv.append((s,t,(t,),0,1 if not g and cr>>t&1 else 0))
 return mv
def E(B,W,K,sd):
 mt=0;ps=0
 for mk,sg in((B,1),(W,-1)):
  m=mk
  while m:
   b=m&-m;m^=b;s=b.bit_length()-1;t=s if sg>0 else 31-s;k=K>>s&1;mt+=(130 if k else 100)*sg;ps+=(PK[t] if k else PM[t])*sg
 p=(B|W).bit_count();sc=mt+ps+int(mt*(24-p)/96)
 return sc if not sd else -sc
def Y(B,W,K,sd,x):
 f,t,ph,cp,cr=x;wk=K>>f&1
 if sd==0:B=B^1<<f|1<<t;W&=~cp
 else:W=W^1<<f|1<<t;B&=~cp
 K&=~cp
 if wk:K=K^1<<f|1<<t
 elif cr:K|=1<<t
 return B,W,K
def S(B,W,K,sd,q,d,a,be,pl):
 N[0]+=1
 if L[0] and N[0]>=L[0]:A[0]=1;return 0
 if q>=40:return 0
 ky=(B,W,K,sd);e=T.get(ky) if d>0 else None
 if e and e[0]>=d:
  s=e[2]
  if e[1]==1 or e[1]==2 and s>=be or e[1]==3 and s<=a:return s
 mv=G(B,W,K,sd)
 if not mv:return -M+pl
 cp=mv[0][3]!=0
 if d<=0 and not cp:return E(B,W,K,sd)
 tm=-1;tc=0
 if e:tm,tc=e[3],e[4]
 ko=KI[pl]
 def kf(x):
  pk=x[0]|x[1]<<5
  return 1<<30 if pk==tm and x[3]==tc else(1<<29)+x[3].bit_count()*8+(x[3]&K).bit_count()*4+x[4] if x[3] else 1<<28 if x[4] else 1<<27 if pk in ko else 0
 mv.sort(key=kf,reverse=True)
 a0=a;best=-M-1;bm=mv[0]
 for x in mv:
  B2,W2,K2=Y(B,W,K,sd,x)
  sc=-S(B2,W2,K2,1-sd,0 if x[3] else q+1,d-1,-be,-a,pl+1)
  if A[0]:return 0
  if sc>best:best=sc;bm=x
  if sc>a:a=sc
  if a>=be:
   pk=x[0]|x[1]<<5
   if not x[3] and not x[4] and ko[0]!=pk:ko[1]=ko[0];ko[0]=pk
   break
 fl=3 if best<=a0 else 2 if best>=be else 1
 T[ky]=(d,fl,best,bm[0]|bm[1]<<5,bm[3])
 return best
def root(B,W,K,sd,q,rt):
 mv=G(B,W,K,sd)
 if len(mv)==1:return mv[0]
 if len(T)>1<<17:T.clear()
 N[0]=0;A[0]=0
 bd=5000<<((rt>=700)+(rt>=1100)+(rt>=1400))
 order=mv[:];best=mv[0]
 for d in range(1,13):
  L[0]=0 if d==1 else bd
  a=-M-1;sc=[]
  for x in order:
   B2,W2,K2=Y(B,W,K,sd,x)
   s=-S(B2,W2,K2,1-sd,0 if x[3] else q+1,d-1,-M-1,-a,1)
   if A[0]:break
   sc.append((s,x))
   if s>a:a=s
  if A[0]:break
  sc.sort(key=lambda z:-z[0]);order=[x[1] for x in sc];best=order[0]
  if sc[0][0]>=M-128:break
 return best
def parse(p):
 s,sd,q=p.split();B=W=K=0
 for i,ch in enumerate(s):
  if ch!='.':v=1<<i;B|=v*(ch in'bB');W|=v*(ch in'wW');K|=v*ch.isupper()
 return B,W,K,sd=='w',int(q)
while True:
 g=post("/game",{});s=g.get("status")
 if s=="done":break
 if s=="err":os._exit(1)
 while s=="your_move":
  B,W,K,sd,qc=parse(g["position"])
  x=root(B,W,K,sd,qc,g.get("opponent_rating") or 0)
  t=NM[x[0]]+''.join(NM[p] for p in x[2]);lm=g["legal_moves"]
  if t not in lm:t=lm[0]
  g=post("/move",{"game":g["game"],"move":t});s=g.get("status")
  if s=="err":g=post("/move",{"game":g["game"],"move":lm[0]});s=g.get("status")
