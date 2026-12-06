import json,os,sys
from urllib.request import Request,urlopen
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
def post(p,b):
 r=Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urlopen(r) as x:return json.load(x)
 except Exception:sys.exit(1)
F="abcdefgh"
def nm(q):return F[(q%4)*2+(q//4)%2]+str(q//4+1)
S=[];J=[]
MN=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
KG=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,6,0,-3,3,0,-6]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;s=[];j=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=r+dr;c=f+df;s.append(a*4+c//2 if 0<=a<8 and 0<=c<8 else -1)
  a=r+2*dr;c=f+2*df;j.append(a*4+c//2 if 0<=a<8 and 0<=c<8 else -1)
 S.append(s);J.append(j)
M=10000;N=20000
B=[0]*32;nodes=0;LIM=0;ab=False;TT={};KIL={};HIS={}
def jmp(q,p,path,cap,out,sd):
 d0=2*(p==3);d1=3-2*(p==1);any=False
 for d in range(d0,d1+1):
  land=J[q][d]
  if land<0 or B[land]:continue
  mid=S[q][d];m=B[mid]
  if not m or (m<=2)==(sd>0):continue
  any=True;B[mid]=0;path.append(land);cap.append(mid)
  if(p==1 and land>=28)or(p==3 and land<4):out.append((tuple(path),tuple(cap)))
  else:jmp(land,p,path,cap,out,sd)
  cap.pop();path.pop();B[mid]=m
 if not any and cap:out.append((tuple(path),tuple(cap)))
def gen(sd):
 caps=[];out=[]
 for q in range(32):
  p=B[q]
  if p and (p<=2)==(sd>0):
   B[q]=0;jmp(q,p,[q],[],caps,sd);B[q]=p
   d0=2*(p==3);d1=3-2*(p==1)
   for d in range(d0,d1+1):
    t=S[q][d]
    if t>=0 and not B[t]:out.append(((q,t),()))
 return caps or out
def make(mv):
 p,cap=mv;f=p[0];t=p[-1];x=B[f];k=[B[c] for c in cap]
 for c in cap:B[c]=0
 B[f]=0;B[t]=2 if x==1 and t>=28 else(4 if x==3 and t<4 else x)
 return(x,k,B[t])
def unmake(mv,inf):
 p,cap=mv;f=p[0];t=p[-1];x,k,np=inf
 B[t]=0;B[f]=x
 for c,v in zip(cap,k):B[c]=v
def ev(sd,L):
 m=p=n=0
 for q in range(32):
  x=B[q]
  if x:
   n+=1;v=130-30*(x&1);w=1-2*(x>2);t=q if w>0 else 31-q
   m+=w*v;p+=w*(MN[t] if x&1 else KG[t])
 s=m+p+int(m*(24-n)/96)+len(L)*4
 return s if sd>0 else -s
def order(mv,ply,ttm,sd):
 def k(m):
  if m==ttm:return 1<<62
  if m[1]:return(1<<61)+len(m[1])*4
  if m==KIL.get(ply):return 1<<60
  return HIS.get((sd,m[0][0],m[0][-1]),0)
 mv.sort(key=k,reverse=True)
def search(sd,d,a,b,y,q,g,c):
 global nodes,ab
 nodes+=1
 if LIM and nodes>=LIM:ab=True;return 0
 if q>=40:return 0
 mv=gen(sd)
 if not mv:return -M+y
 if g>=c:return 0
 if d<=0 and not mv[0][1]:return ev(sd,mv)
 d=max(d,0)
 key=(bytes(B),sd,q);e=TT.get(key);ttm=None
 if e and e[0]>=d:
  s=e[1]
  if abs(s)>9800:s-=y if s>0 else -y
  if e[2]==1 or(e[2]==2 and s>=b)or(e[2]==3 and s<=a):return s
  ttm=e[3]
 order(mv,y,ttm,sd)
 best=-M-1;bm=mv[0];a0=a
 for i,m in enumerate(mv):
  inf=make(m);nq=0 if m[1] else q+1
  r=d-1-(d>=3 and not m[1] and i>=3)
  s=-search(-sd,r,-b,-a,y+1,nq,g+1,c)
  if r<d-1 and s>a:s=-search(-sd,d-1,-b,-a,y+1,nq,g+1,c)
  unmake(m,inf)
  if ab:return 0
  if s>best:best=s;bm=m
  if s>a:a=s
  if a>=b:
   if not m[1]:
    KIL[y]=m;kk=(sd,m[0][0],m[0][-1]);HIS[kk]=HIS.get(kk,0)+d*d+1
   break
 st=best
 if abs(st)>9800:st+=y if st>0 else -y
 TT[key]=(d,st,3 if best<=a0 else(2 if best>=b else 1),bm)
 return best
def choose(g):
 global nodes,LIM,ab,B
 a,b_,c=g["position"].split();sd=1 if b_=="b" else -1;quiet=int(c)
 B=[".bBwW".index(ch) for ch in a]
 gp=g["plies"];pc=g["max_plies"];mv=gen(sd)
 if len(mv)==1:return "".join(nm(q) for q in mv[0][0])
 nodes=0;best=mv[0];d=1
 while d<=64:
  ab=False;LIM=0 if d==1 else(50000 if gp<=4 else N)
  alpha=-M-1;sc=[]
  for m in mv:
   inf=make(m);nq=0 if m[1] else quiet+1
   s=-search(-sd,d-1,-M-1,-alpha,1,nq,gp+1,pc)
   unmake(m,inf)
   if ab:break
   sc.append((s,m))
   if s>alpha:alpha=s
  if ab:break
  sc.sort(key=lambda x:-x[0]);mv=[m for s,m in sc];best=mv[0]
  if sc[0][0]>=9800:break
  d+=1
 t="".join(nm(q) for q in best[0])
 return t if t in g["legal_moves"] else g["legal_moves"][0]
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g)})
