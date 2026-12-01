import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(r) as x:return json.load(x)
 except Exception:return None
F="abcdefgh"
NM=["%s%d"%(F[(q%4)*2+(q//4)%2],q//4+1) for q in range(32)]
R=[1,1,-1,-1];D=[-1,1,-1,1]
ST=[[-1]*4 for _ in range(32)];JP=[[-1]*4 for _ in range(32)];MD=[[-1]*4 for _ in range(32)]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2
 for d in range(4):
  a=r+R[d];c=f+D[d]
  if 0<=a<8 and 0<=c<8:ST[q][d]=a*4+c//2;MD[q][d]=a*4+c//2
  a+=R[d];c+=D[d]
  if 0<=a<8 and 0<=c<8:JP[q][d]=a*4+c//2
MB=[];KB=[]
for q in range(32):
 r=q//4;f=(q%4)*2+r%2
 MB.append(100+r*6+(6 if f in(3,4) else 3 if f in(2,5) else 0)+(8 if r==0 else 2 if r==1 else 0))
 KB.append(170+(7-abs(2*f-7))+(7-abs(2*r-7)))
MW=[MB[(7-q//4)*4+q%4] for q in range(32)]
def sq(n):return (int(n[1])-1)*4+(ord(n[0])-97)//2
def caps(b,s,q,p,pa,o):
 an=0
 for d in (range(4) if p%2==0 else range(2) if s==0 else range(2,4)):
  t=JP[q][d]
  if t<0:continue
  m=MD[q][d];e=b[m]
  if e and (e>2)==(s==0) and not b[t]:
   an=1
   n=bytearray(b);n[q]=0;n[m]=0
   if p%2 and (t>27 if s==0 else t<4):n[t]=p+1;o.append(pa+(t,));continue
   n[t]=p;caps(bytes(n),s,t,p,pa+(t,),o)
 if not an and len(pa)>1:o.append(pa)
def gen(b,s):
 o=[]
 for q,p in enumerate(b):
  if p and (p>2)==(s==1):caps(b,s,q,p,(q,),o)
 if o:return o
 for q,p in enumerate(b):
  if p and (p>2)==(s==1):
   for d in (range(4) if p%2==0 else range(2) if s==0 else range(2,4)):
    t=ST[q][d]
    if t>=0 and not b[t]:o.append((q,t))
 return o
def app(b,m):
 n=bytearray(b);p=n[m[0]];n[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(c//4-a//4)==2:
   ra=a//4;fa=(a%4)*2+ra%2;rc=c//4;fc=(c%4)*2+rc%2
   n[((ra+rc)//2)*4+((fa+fc)//2)//2]=0
 if p%2 and (m[-1]>27 or m[-1]<4):p+=1
 n[m[-1]]=p
 return bytes(n)
def ev(b,s):
 t=0;E=30 if 32-b.count(0)<=8 else 0
 for q,p in enumerate(b):
  if p==1:t+=MB[q]
  elif p==2:t+=KB[q]+E
  elif p==3:t-=MW[q]
  elif p==4:t-=KB[q]+E
 return t if s==0 else -t
TT={};N=0;LIM=18000;KL=[0]*16;H={}
class A(Exception):pass
def sr(b,s,d,a,be):
 global N
 N+=1
 if N>LIM:raise A
 k=(b,s);e=TT.get(k);a0=a
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 mv=gen(b,s)
 if not mv:return-9999-d
 cp=abs(mv[0][1]//4-mv[0][0]//4)==2
 if d<=0 and not cp:return ev(b,s)
 tm=e[3] if e else None
 def ok(m):
  v=(10000 if m==tm else 5000 if m==KL[d] else 0)+H.get((m[0],m[1]),0)
  if abs(m[1]//4-m[0]//4)==2:
   for dd in range(4):
    if JP[m[0]][dd]==m[1]:v+=300 if b[MD[m[0]][dd]]%2==0 else 200;break
  if m[-1]>27 or m[-1]<4:v+=50
  return -v
 mv.sort(key=ok)
 bs=None;v=-10**9;nd=d-1 if d>0 else 0
 for m in mv:
  w=-sr(app(b,m),1-s,nd,-be,-a)
  if w>v:v=w;bs=m
  if v>a:a=v
  if a>=be:
   if abs(m[1]//4-m[0]//4)!=2:KL[d]=m;H[(m[0],m[1])]=H.get((m[0],m[1]),0)+d*d
   break
 TT[k]=(d,v,0 if v>a0 and v<be else 1 if v>=be else 2,bs)
 return v
def choose(b,s,legal):
 if len(legal)==1:return legal[0]
 ms=[]
 for m in legal:
  ms.append(tuple(sq(m[i:i+2]) for i in range(0,len(m),2)))
 bm=ms[0]
 for d in range(1,11):
  global N
  N=0
  try:
   a=-10**9;bv=-10**9;cm=None
   for m in ms:
    w=-sr(app(b,m),1-s,d-1,-10**9,-a)
    if w>bv:bv=w;cm=m
    if w>a:a=w
   bm=cm;ms.remove(cm);ms.insert(0,cm)
  except A:break
 return "".join(NM[q] for q in bm)
while 1:
 g=post("/game",{})
 if not g or g.get("status")=="done":break
 while g.get("status")=="your_move":
  pos=g["position"];b=bytes(".bBwW".index(c) for c in pos.split()[0]);s=0 if pos.split()[1]=="b" else 1
  LIM=18000 if g["plies"]<100 else 12000 if g["plies"]<160 else 8000 if g["plies"]<240 else 5000
  mv=choose(b,s,g["legal_moves"])
  h=post("/move",{"game":g["game"],"move":mv})
  if not h:h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  g=h
  if not g:break
 print("game %s: %s by %s"%(g.get("game"),g.get("outcome"),g.get("reason")),file=sys.stderr)
