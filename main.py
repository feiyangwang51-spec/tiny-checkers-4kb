import json,os,sys
from urllib import request as R
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit()
NB=[];RK=[];FL=[]
for i in range(32):
 r,k=divmod(i,4);f=2*k+(r&1);RK.append(r);FL.append(f);ns=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2,f2=r+dr,f+df
  ns.append(r2*4+(f2-(r2&1))//2 if 0<=r2<8 and 0<=f2<8 else -1)
 NB.append(ns)
D={1:(0,1),2:(0,1,2,3),3:(2,3),4:(0,1,2,3)}
MIR=[(7-RK[i])*4+((7-FL[i])-((7-RK[i])&1))//2 for i in range(32)]
PC={"b":1,"B":2,"w":3,"W":4}
def mid(a,b):
 r=(RK[a]+RK[b])//2;f=(FL[a]+FL[b])//2;return r*4+(f-(r&1))//2
def jmp(b,s,p,path,out):
 bl=p<3
 for d in D[p]:
  m=NB[s][d]
  if m<0:continue
  l=NB[m][d]
  if l<0:continue
  q=b[m]
  if q and(q<3)!=bl and not b[l]:
   b[s]=0;b[m]=0;b[l]=p
   if p==1 and l>27 or p==3 and l<4:out.append(path+(l,))
   else:
    n=len(out);jmp(b,l,p,path+(l,),out)
    if len(out)==n:out.append(path+(l,))
   b[s]=p;b[m]=q;b[l]=0
def gen(b,sd):
 cp=[]
 for s in range(32):
  p=b[s]
  if p and(p<3)==(sd==0):jmp(b,s,p,(s,),cp)
 if cp:return cp
 mv=[]
 for s in range(32):
  p=b[s]
  if p and(p<3)==(sd==0):
   for d in D[p]:
    t=NB[s][d]
    if t>=0 and not b[t]:mv.append((s,t))
 return mv
def apl(b,mv):
 b=b[:];p=b[mv[0]];b[mv[0]]=0;pv=mv[0];cap=False
 for t in mv[1:]:
  if abs(RK[t]-RK[pv])==2:b[mid(pv,t)]=0;cap=True
  pv=t
 if p==1 and mv[-1]>27:p=2
 elif p==3 and mv[-1]<4:p=4
 b[mv[-1]]=p;return b,cap
def ev(b):
 s=0
 for i,p in enumerate(b):
  if p==1:s+=100+4*RK[i]+(6 if FL[i]in(3,4)and 1<RK[i]<6 else 0)+(6 if RK[i]==0 else 0)
  elif p==2:s+=285+(8 if FL[i]in(3,4)and 2<RK[i]<5 else 0)
  elif p==3:
   j=MIR[i];s-=100+4*RK[j]+(6 if FL[j]in(3,4)and 1<RK[j]<6 else 0)+(6 if RK[j]==0 else 0)
  elif p==4:
   j=MIR[i];s-=285+(8 if FL[j]in(3,4)and 2<RK[j]<5 else 0)
 return s
INF=10**7;ND=[0];BD=8000;TT={};KL={}
class Ab(Exception):pass
def qs(b,sd,a,be,nc):
 ND[0]+=1
 if ND[0]>BD:raise Ab
 if nc>=40:return 0
 cp=[]
 for s in range(32):
  p=b[s]
  if p and(p<3)==(sd==0):jmp(b,s,p,(s,),cp)
 if not cp:
  v=ev(b);return v if sd==0 else -v
 bs=-INF
 for mv in cp:
  nb,_=apl(b,mv);v=-qs(nb,sd^1,-be,-a,0)
  if v>bs:bs=v
  if v>a:a=v
  if a>=be:break
 return bs
def sr(b,sd,dp,a,be,pl,nc):
 ND[0]+=1
 if ND[0]>BD:raise Ab
 if nc>=40:return 0
 if dp<=0:return qs(b,sd,a,be,nc)
 k=(bytes(b),sd);e=TT.get(k);tm=None
 if e:
  ed,evv,ef,em=e
  if ed>=dp:
   if ef==0:return evv
   if ef==1:a=max(a,evv)
   else:be=min(be,evv)
   if a>=be:return evv
  tm=em
 ms=gen(b,sd)
 if not ms:return -INF+pl
 def ky(mv):
  sc=10**6 if mv==tm else 0;pv=mv[0];cn=0
  for t in mv[1:]:
   if abs(RK[t]-RK[pv])==2:cn+=1+(1 if b[mid(pv,t)]in(2,4)else 0)
   pv=t
  return sc+1000*cn+(100 if not cn and mv in KL.get(pl,())else 0)
 ms.sort(key=ky,reverse=True)
 bs=-INF;bm=ms[0];a0=a
 for mv in ms:
  nb,cap=apl(b,mv);v=-sr(nb,sd^1,dp-1,-be,-a,pl+1,0 if cap else nc+1)
  if v>bs:bs=v;bm=mv
  if v>a:a=v
  if a>=be:
   kl=KL.setdefault(pl,[])
   if mv not in kl:kl.insert(0,mv);del kl[2:]
   break
 TT[k]=(dp,bs,2 if bs<=a0 else 1 if bs>=be else 0,bm)
 return bs
def choose(b,sd,nc):
 ms=gen(b,sd)
 if len(ms)==1:return ms[0]
 bs=ms[0];ND[0]=0;dp=1
 while dp<=24:
  try:
   sc=[];a=-INF
   for mv in ms:
    nb,cap=apl(b,mv);v=-sr(nb,sd^1,dp-1,-INF,-a,1,0 if cap else nc+1);sc.append((v,mv))
    if v>a:a=v
   sc.sort(key=lambda t:-t[0]);ms=[m for _,m in sc];bs=ms[0]
  except Ab:break
  dp+=1
 return bs
def post(pth,body):
 q=R.Request(E+pth,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with R.urlopen(q)as r:return json.load(r)
def nm(i):return "abcdefgh"[FL[i]]+str(RK[i]+1)
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   f=g["position"].split();b=[PC.get(c,0)for c in f[0]];sd=0 if f[1]=="b" else 1;nc=int(f[2])if len(f)>2 else 0
   name="".join(nm(s)for s in choose(b,sd,nc))
   if name not in g["legal_moves"]:name=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":name})
  print("game",g["game"],g.get("outcome"),file=sys.stderr)
