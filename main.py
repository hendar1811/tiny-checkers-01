import json,os,sys
from urllib.request import*
U=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("no env")
F="abcdefgh"
D=[(-1,-1),(-1,1),(1,-1),(1,1)]
def N(i,dr,df):
 r,f=i//4,(i%4)*2+i//4%2;r+=dr;f+=df
 return r*4+f//2 if 0<=r<8 and 0<=f<8 else -1
S=[[N(i,dr,df)for dr,df in D]for i in range(32)]
PM=[int(c)for c in"44441111233234434554566567768888"]
PK=[int(c)for c in"01101221123223211232123211210110"]
K=175;L=15000;C=[0];TT={};KL=[0]*24;HS={}
def sq(i):return F[(i%4)*2+i//4%2]+str(i//4+1)
def idx(s):return (int(s[1])-1)*4+(ord(s[0])-97)//2
def md(a,c):return ((a//4+c//4)//2)*4+(((a%4)*2+a//4%2+(c%4)*2+c//4%2)//2)//2
def vic(b,pa):
 if abs(pa[1]//4-pa[0]//4)!=2:return 0
 q=b[md(pa[0],pa[1])]
 return 175 if abs(q)==2 else 100
def jumps(b,i,p,s,k,pa,out):
 f=0
 for d in range(4):
  if not k and((s>0 and d<2)or(s<0 and d>=2)):continue
  j=S[i][d]
  if j<0:continue
  l=S[j][d]
  if l<0:continue
  q=b[j]
  if q and(q>0)!=(s>0)and not b[l]:
   f=1;b[i]=0;b[j]=0;b[l]=p
   if not k and((s>0 and l>27)or(s<0 and l<4)):out.append(pa+(l,))
   else:jumps(b,l,p,s,k,pa+(l,),out)
   b[i]=p;b[j]=q;b[l]=0
 if not f and len(pa)>1:out.append(pa)
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p and(p>0)==(s>0):jumps(b,i,p,s,abs(p)==2,(i,),c)
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p and(p>0)==(s>0):
   k=abs(p)==2
   for d,t in enumerate(S[i]):
    if t>=0 and not b[t] and(k or(s>0 and d>1)or(s<0 and d<2)):m.append((i,t))
 return m
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p==1:t+=100+PM[i];n+=1
  elif p==2:t+=K+PK[i];n+=1
  elif p==-1:t-=100+PM[31-i];n+=1
  elif p==-2:t-=K+PK[31-i];n+=1
 t+=t*(24-n)//96
 return t if s>0 else -t
def do(b,pa):
 p=b[pa[0]];b[pa[0]]=0;cap=[];a=pa[0]
 for c in pa[1:]:
  if c//4-a//4 in(2,-2):
   m=md(a,c);cap.append((m,b[m]));b[m]=0
  a=c
 if p==1 and pa[-1]>27:p=2
 elif p==-1 and pa[-1]<4:p=-2
 b[pa[-1]]=p
 return cap
def un(b,pa,p,cap):
 b[pa[-1]]=0
 for m,q in cap:b[m]=q
 b[pa[0]]=p
class X(Exception):pass
def qs(b,s,a,be):
 C[0]+=1
 if C[0]>L:raise X
 v=ev(b,s)
 if v>=be:return be
 if v>a:a=v
 ms=gen(b,s)
 if not ms:return -99999
 ms=[pa for pa in ms if abs(pa[1]//4-pa[0]//4)==2]
 ms.sort(key=lambda pa:vic(b,pa),reverse=True)
 for pa in ms:
  p=b[pa[0]];cap=do(b,pa)
  v=-qs(b,-s,-be,-a)
  un(b,pa,p,cap)
  if v>=be:return be
  if v>a:a=v
 return a
def sr(b,s,d,a,be):
 C[0]+=1
 if C[0]>L:raise X
 if d<=0:return qs(b,s,a,be)
 key=(tuple(b),s);e=TT.get(key);tm=None
 if e and e[0]>=d:
  _,v,f,tm=e
  if f==0:return v
  if f==1 and v>=be:return v
  if f==2 and v<=a:return v
 ms=gen(b,s)
 if not ms:return -100000-d
 ms.sort(key=lambda pa:((pa==tm)*100000+vic(b,pa)*10+(pa==KL[d])*1000+min(HS.get((pa[0],pa[-1]),0),900)),reverse=True)
 bv=-10**9;oa=a;fl=0
 for j,pa in enumerate(ms):
  p=b[pa[0]];cap=do(b,pa)
  if j:v=-sr(b,-s,d-1,-a-1,-a)
  else:v=-sr(b,-s,d-1,-be,-a)
  if j and a<v<be:v=-sr(b,-s,d-1,-be,-a)
  un(b,pa,p,cap)
  if v>bv:bv=v;tm=pa
  if v>a:a=v
  if a>=be:
   fl=1;KL[d]=pa;h=(pa[0],pa[-1]);HS[h]=HS.get(h,0)+d*d;break
 TT[key]=(d,bv,fl if fl else(2 if bv<=oa else 0),tm)
 return bv
def best(b,s,legal):
 if len(legal)==1:return legal[0]
 TT.clear();bm=legal[0];d=1;rs={}
 while d<=20:
  C[0]=0;sc=-10**9;cur=None;a=-10**9;ns={}
  try:
   for pa in sorted(legal,key=lambda pa:-rs.get(pa,0)):
    p=b[pa[0]];cap=do(b,pa)
    v=-sr(b,-s,d-1,-10**9,-a)
    un(b,pa,p,cap)
    ns[pa]=v
    if v>sc:sc,cur=v,pa
    if v>a:a=v
  except X:break
  bm=cur;rs=ns;d+=1
 return bm
def post(p,bo):
 r=Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with urlopen(r)as x:return json.load(x)
 except Exception as e:sys.exit(f"{p}: {e}")
M={'b':1,'B':2,'w':-1,'W':-2,'.':0}
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  ps=g["position"].split();b=[M[c]for c in ps[0]];s=1 if ps[1]=="b" else -1
  lg=[]
  for mv in g["legal_moves"]:
   lg.append(tuple(idx(mv[i:i+2])for i in range(0,len(mv),2)))
  pa=best(b,s,lg)
  g=post("/move",{"game":g["game"],"move":"".join(sq(i)for i in pa)})
