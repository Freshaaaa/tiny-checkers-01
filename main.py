import json,os,sys
# Tiny Checkers v8: alpha-beta + TT + killer/history + LMR + quiescence.
# Node budget NB=20000 per move (50000 on opening plies); trial 0 Elo 1274.
from urllib.request import Request,urlopen
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
def post(p,b):
 r=Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urlopen(r) as x:return json.load(x)
 except Exception:sys.exit(1)
FL="abcdefgh"
def sq(q):return FL[(q%4)*2+(q//4)%2]+str(q//4+1)
ST=[];JM=[]
PM=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
PK=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,6,0,-3,3,0,-6]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2;a=[];b=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  x=r+dr;y=f+df;a.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
  x=r+2*dr;y=f+2*df;b.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
 ST.append(a);JM.append(b)
MT=10000;NB=20000
BD=[0]*32;nd=0;LM=0;ab=False;TB={};KL={};HS={}
def jp(q,p,ph,cp,ou,sd):
 lo=2*(p==3);hi=3-2*(p==1);an=False
 for d in range(lo,hi+1):
  ln=JM[q][d]
  if ln<0 or BD[ln]:continue
  md=ST[q][d];v=BD[md]
  if not v or (v<=2)==(sd>0):continue
  an=True;BD[md]=0;ph.append(ln);cp.append(md)
  if(p==1 and ln>=28)or(p==3 and ln<4):ou.append((tuple(ph),tuple(cp)))
  else:jp(ln,p,ph,cp,ou,sd)
  cp.pop();ph.pop();BD[md]=v
 if not an and cp:ou.append((tuple(ph),tuple(cp)))
def gn(sd):
 cp=[];ou=[]
 for q in range(32):
  p=BD[q]
  if p and (p<=2)==(sd>0):
   BD[q]=0;jp(q,p,[q],[],cp,sd);BD[q]=p
   lo=2*(p==3);hi=3-2*(p==1)
   for d in range(lo,hi+1):
    t=ST[q][d]
    if t>=0 and not BD[t]:ou.append(((q,t),()))
 return cp or ou
def do(mv):
 ph,cp=mv;f=ph[0];t=ph[-1];x=BD[f];k=[BD[c] for c in cp]
 for c in cp:BD[c]=0
 BD[f]=0;BD[t]=2 if x==1 and t>=28 else(4 if x==3 and t<4 else x)
 return(x,k,BD[t])
def un(mv,inf):
 ph,cp=mv;f=ph[0];t=ph[-1];x,k,np=inf
 BD[t]=0;BD[f]=x
 for c,v in zip(cp,k):BD[c]=v
def ev(sd,L):
 m=p=n=0
 for q in range(32):
  x=BD[q]
  if x:
   n+=1;v=130-30*(x&1);w=1-2*(x>2);t=q if w>0 else 31-q
   m+=w*v;p+=w*(PM[t] if x&1 else PK[t])
 s=m+p+int(m*(24-n)/96)+len(L)*4
 return s if sd>0 else -s
def od(mv,ply,tm,sd):
 def k(m):
  if m==tm:return 1<<62
  if m[1]:return(1<<61)+len(m[1])*4
  if m==KL.get(ply):return 1<<60
  return HS.get((sd,m[0][0],m[0][-1]),0)
 mv.sort(key=k,reverse=True)
def sr(sd,d,a,b,y,q,g,c):
 global nd,ab
 nd+=1
 if LM and nd>=LM:ab=True;return 0
 if q>=40:return 0
 mv=gn(sd)
 if not mv:return -MT+y
 if g>=c:return 0
 if d<=0 and not mv[0][1]:return ev(sd,mv)
 d=max(d,0)
 key=(bytes(BD),sd,q);e=TB.get(key);tm=None
 if e and e[0]>=d:
  s=e[1]
  if abs(s)>9800:s-=y if s>0 else -y
  if e[2]==1 or(e[2]==2 and s>=b)or(e[2]==3 and s<=a):return s
  tm=e[3]
 od(mv,y,tm,sd)
 best=-MT-1;bm=mv[0];a0=a
 for i,m in enumerate(mv):
  inf=do(m);nq=0 if m[1] else q+1
  r=d-1-(d>=3 and not m[1] and i>=3)
  s=-sr(-sd,r,-b,-a,y+1,nq,g+1,c)
  if r<d-1 and s>a:s=-sr(-sd,d-1,-b,-a,y+1,nq,g+1,c)
  un(m,inf)
  if ab:return 0
  if s>best:best=s;bm=m
  if s>a:a=s
  if a>=b:
   if not m[1]:
    KL[y]=m;kk=(sd,m[0][0],m[0][-1]);HS[kk]=HS.get(kk,0)+d*d+1
   break
 st=best
 if abs(st)>9800:st+=y if st>0 else -y
 TB[key]=(d,st,3 if best<=a0 else(2 if best>=b else 1),bm)
 return best
def pick(g):
 global nd,LM,ab,BD
 a,b_,c=g["position"].split();sd=1 if b_=="b" else -1;quiet=int(c)
 BD=[".bBwW".index(ch) for ch in a]
 gp=g["plies"];pc=g["max_plies"];mv=gn(sd)
 if len(mv)==1:return "".join(sq(q) for q in mv[0][0])
 nd=0;best=mv[0];d=1
 while d<=64:
  ab=False;LM=0 if d==1 else(50000 if gp<=4 else NB)
  al=-MT-1;sc=[]
  for m in mv:
   inf=do(m);nq=0 if m[1] else quiet+1
   s=-sr(-sd,d-1,-MT-1,-al,1,nq,gp+1,pc)
   un(m,inf)
   if ab:break
   sc.append((s,m))
   if s>al:al=s
  if ab:break
  sc.sort(key=lambda x:-x[0]);mv=[m for s,m in sc];best=mv[0]
  if sc[0][0]>=9800:break
  d+=1
 t="".join(sq(q) for q in best[0])
 return t if t in g["legal_moves"] else g["legal_moves"][0]
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":pick(g)})
