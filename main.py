import urllib.request as w,json,os,random
U=os.environ["MAKEFUN_ENV_URL"]
def q(u,b):
 return json.load(w.urlopen(w.Request(U+u,data=json.dumps(b).encode(),headers={"content-type":"application/json"}),timeout=9))
KV=200;MA=100000;NOD=30000;R=range(32)
ST=[];JU=[];MI=[];PM=[0]*32;PK=[0]*32
for t in R:
 r=t>>2;f=(t&3)*2+(r&1);s=[];j=[];m=[]
 for a,b in((1,1),(1,-1),(-1,1),(-1,-1)):
  x,y=r+a,f+b;z=x*4+y//2 if 0<=x<8 and 0<=y<8 else -1
  s.append(z);m.append(x*4+y//2)
  x,y=r+2*a,f+2*b
  j.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
 ST.append(tuple(s));JU.append(tuple(j));MI.append(tuple(m))
 PM[t]=r*6+(2<=f<=5)*4+6*(r==0)+2*(r==1)
 PK[t]=10-abs(2*f-7)-abs(2*r-7)
C=lambda p,t:abs(p)==1 and(t>=28 if p>0 else t<4)
g=random.Random(7);Z=[g.getrandbits(64)for _ in[0]*161]
MV=[-KV,-100,0,100,KV];K=range(4)
B=[0]*32;SD=1;Q=EV=MT=NP=H=ND=0
TT={};HI=[0]*1024;KI=[0]*128;UD=[]
class AB(Exception):pass
DR=[K,(2,3),0,(0,1),K]
vl=lambda c,t:(100+PM[t])if c==1 else(KV+PK[t])if c==2 else -vl(-c,31-t)
def dfs(q,pc,f0,cp,cm,L):
 b=B;any=0
 for d in DR[pc+2]:
  l=JU[q][d]
  if l<0 or b[l]:continue
  m=MI[q][d];v=b[m]
  if not v or(v>0)==(SD>0):continue
  any=1;b[m]=0
  if C(pc,l):L.append((f0,l,cp+(m,),1,cm|(1<<m)))
  else:b[l]=pc;dfs(l,pc,f0,cp+(m,),cm|(1<<m),L);b[l]=0
  b[m]=v
 if not any and cp:L.append((f0,q,cp,0,cm))
def gen():
 b=B;L=[];Q2=[]
 for q in R:
  pc=b[q]
  if pc and(pc>0)==(SD>0):
   b[q]=0;dfs(q,pc,q,(),0,L);b[q]=pc
   if not L:
    for d in DR[pc+2]:
     t=ST[q][d]
     if t>=0 and not b[t]:Q2.append((q,t,(),1 if C(pc,t)else 0,0))
 return(L,1)if L else(Q2,0)
def make(m):
 global SD,Q,EV,MT,NP,H
 f,t,cp,cr,cm=m;pc=B[f]
 UD.append((f,t,cp,tuple(B[s] for s in cp),pc,cr,Q,H,EV,MT,NP))
 H^=Z[(pc+2)*32+f];EV-=vl(pc,f);MT-=MV[pc+2]
 for s in cp:
  v=B[s];H^=Z[(v+2)*32+s];EV-=vl(v,s);MT-=MV[v+2];NP-=1;B[s]=0
 n=pc*2 if cr else pc
 B[f]=0;B[t]=n;H^=Z[(n+2)*32+t];EV+=vl(n,t);MT+=MV[n+2];H^=Z[160];SD=-SD;Q=0 if cp else Q+1
def unmake():
 global SD,Q,EV,MT,NP,H
 f,t,cp,vs,pc,cr,Q,H,EV,MT,NP=UD.pop()
 B[f]=pc
 if t!=f:B[t]=0
 for s,v in zip(cp,vs):B[s]=v
 SD=-SD
def search(a,be,dep,ply):
 global ND
 ND+=1
 if ND>NOD:raise AB
 if Q>=40:return 0
 e=TT.get(H);ttm=None
 if e:
  d0,fl,sc,mv0=e;ttm=mv0
  if d0>=dep:
   if fl==1:return sc
   if fl==2:a=max(a,sc)
   else:be=min(be,sc)
   if a>=be:return sc
 ms,cap=gen()
 if not ms:return -MA+ply
 if dep<=0 and not cap:return(EV+MT*(24-NP)//96)*SD
 ms.sort(key=lambda m:(m==ttm,KI[ply]==m[0]*32+m[1],HI[m[0]*32+m[1]]),reverse=True)
 a0=a;best=-MA;bm=None
 for i,m in enumerate(ms):
  make(m)
  try:
   rd=dep-1-(not m[2]and min(dep,i)>2)
   v=-search(-be,-a,rd,ply+1)
   if rd<dep-1 and v>a:v=-search(-be,-a,dep-1,ply+1)
  finally:unmake()
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:
   if not m[2]:HI[m[0]*32+m[1]]+=dep*dep;KI[ply]=m[0]*32+m[1]
   break
 TT[H]=(dep,1+(best>=be)+(best<=a0)*2,best,bm)
 return best
def pmv(s):
 ps=[(ord(s[i])-97,int(s[i+1])-1)for i in range(0,len(s),2)];sq=[r*4+f//2 for f,r in ps];cp=[]
 for (f1,r1),(f2,r2) in zip(ps,ps[1:]):
  if abs(r2-r1)==2:cp.append(((r1+r2)//2)*4+(f1+f2)//4)
 pc=B[sq[0]];cr=1 if C(pc,sq[-1])else 0
 return(sq[0],sq[-1],tuple(cp),cr,sum(1<<q for q in cp))
def choose(l):
 global ND
 if len(l)==1:return l[0]
 if len(TT)>2e5:TT.clear()
 r=[(s,pmv(s))for s in l];b=l[0];ND=0
 for d in range(1,80):
  c={};a=-MA
  try:
   for s,m in r:
    make(m)
    try:
     v=-search(-a-1,-a,d-1,1)
     if v>a:v=-search(-MA,-a,d-1,1)
     c[s]=v;a=max(a,v)
    finally:unmake()
  except AB:break
  b=max(c,key=c.get);r.sort(key=lambda x:-c[x[0]])
  if c[b]>=MA-100:break
 return b
def setup(t):
 global SD,Q,EV,MT,NP,H
 a,b,c=t.split();EV=0;MT=0;NP=0;H=0
 for i,ch in enumerate(a):
  v=[1,2,-1,-2,0]["bBwW".find(ch)];B[i]=v
  if v:H^=Z[(v+2)*32+i];EV+=vl(v,i);MT+=MV[v+2];NP+=1
 SD=2*(b=='b')-1
 if SD<0:H^=Z[160]
 Q=int(c)
def main():
 while 1:
  g=q("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   setup(g["position"])
   g=q("/move",{"game":g["game"],"move":choose(g["legal_moves"])})
if __name__=="__main__":main()
