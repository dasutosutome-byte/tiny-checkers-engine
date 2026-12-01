import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
AD=[]
for i in range(32):
 r=i//4;f=(i%4)*2+(r&1);t=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:
   j=a*4+(b-(a&1))//2;c,d=r+2*dr,f+2*df
   k=c*4+(d-(c&1))//2 if 0<=c<8 and 0<=d<8 else -1
   t.append((j,k,dr))
 AD.append(tuple(t))
TT={};N=[0];BUD=6000;K=[0]*24;H={};A=(0,0,2,4,7,11,16,0)
class O(Exception):pass
def cap(b,s,i,p,pa,va,ou):
 m=0
 for j,k,dr in AD[i]:
  q=b[j]
  if q and (q-1)//2!=s and k>=0 and not b[k] and(p%2==0 or(p==1)==(dr>0)):
   v=130 if q%2==0 else 100;b[i]=0;b[j]=0;b[k]=p
   if(p==1 and k>27)or(p==3 and k<4):ou.append((pa+(k,),va+v))
   else:cap(b,s,k,p,pa+(k,),va+v,ou)
   b[i]=p;b[j]=q;b[k]=0;m=1
 if not m and len(pa)>1:ou.append((pa,va))
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p and (p-1)//2==s:cap(b,s,i,p,(i,),0,c)
 if c:return c,1
 o=[]
 for i,p in enumerate(b):
  if p and (p-1)//2==s:
   for j,k,dr in AD[i]:
    if not b[j] and(p%2==0 or(s==0)==(dr>0)):
     o.append(((i,j),40 if(p==1 and j>27)or(p==3 and j<4)else 5))
 return o,0
def ev(b):
 s=0;n=0;t=0
 for i,p in enumerate(b):
  if p:
   n+=1;r=i//4;f=(i%4)*2+(r&1);g=1 if p<3 else-1
   if p%2:
    q=r if p==1 else 7-r;h=f if p==1 else 7-f;u=A[q]+(3 if 2<=q<=5 and 2<=h<=5 else 0)-(h==0 or h==7)+(8 if q==0 and h in(2,6)else 4 if q==0 and h==4 else 0);v=g*(100+u);t+=g*100
   else:
    u=3*(min(f,7-f)+min(r,7-r))-6;v=g*(130+u);t+=g*130
   s+=v
 return s+t*(24-n)//96
def ap(b,mv):
 p=b[mv[0]];b[mv[0]]=0;c=[]
 for a,d in zip(mv,mv[1:]):
  if abs(d//4-a//4)==2:
   for j,k,dr in AD[a]:
    if k==d:c.append((j,b[j]));b[j]=0;break
 b[mv[-1]]=p+1 if(p==1 and mv[-1]>27)or(p==3 and mv[-1]<4)else p
 return p,c
def un(b,mv,z):
 p,c=z;b[mv[-1]]=0
 for j,v in c:b[j]=v
 b[mv[0]]=p
def qs(b,s,a,be,q):
 st=ev(b) if s==0 else -ev(b)
 if st>=be:return be
 if st>a:a=st
 if q<=0:return a
 ms,cp=gen(b,s)
 if not cp:
  return -99999 if not ms else a
 for mv,sc in sorted(ms,key=lambda x:-x[1]):
  z=ap(b,mv);r=-qs(b,1-s,-be,-a,q-1);un(b,mv,z)
  if r>=be:return be
  if r>a:a=r
 return a
def ab(b,s,d,a,be,nc,pl):
 if nc>=40:return 0
 ky=(bytes(b),s,d);e=TT.get(ky);ao=a
 if e:
  sc,fl,bm=e
  if fl==0:return sc
  if fl==1 and sc>=be:return sc
  if fl==2 and sc<=a:return sc
 else:bm=None
 ms,cp=gen(b,s)
 if not ms:return-99999+pl
 if d==0:return qs(b,s,a,be,8)
 N[0]+=1
 if N[0]>BUD:raise O
 ms.sort(key=lambda x:-(x[1]+(H.get((x[0][0],x[0][-1]),0)if x[1]<100 else 0)+(10000 if x[0]==bm else 9000 if x[0]==K[pl] else 0)))
 bs=-999999;bb=None
 for j,(mv,sc) in enumerate(ms):
  z=ap(b,mv)
  if j:
   r=-ab(b,1-s,d-1,-a-1,-a,0 if cp else nc+1,pl+1)
   if a<r<be:r=-ab(b,1-s,d-1,-be,-a,0 if cp else nc+1,pl+1)
  else:r=-ab(b,1-s,d-1,-be,-a,0 if cp else nc+1,pl+1)
  un(b,mv,z)
  if r>bs:bs=r;bb=mv
  if r>a:a=r
  if a>=be:
   if not cp:K[pl]=mv;H[(mv[0],mv[-1])]=H.get((mv[0],mv[-1]),0)+d*d
   break
 TT[ky]=(bs,1 if a>=be else 0 if bs>ao else 2,bb)
 if len(TT)>400000:TT.clear()
 return bs
def sq(n):return "abcdefgh"[(n%4)*2+(n//4&1)]+str(n//4+1)
def idx(n):return(int(n[1])-1)*4+(ord(n[0])-97-((int(n[1])-1)&1))//2
def parse(pos):
 f=pos.split();b=[0]*32
 for i,ch in enumerate(f[0]):b[i]=".bBwW".index(ch)
 return b,0 if f[1]=="b" else 1,int(f[2])
def choose(pos,legal):
 b,s,nc=parse(pos)
 if len(legal)==1:return legal[0]
 lm=[tuple(idx(m[i:i+2])for i in range(0,len(m),2))for m in legal]
 sc={m:0 for m in lm};best=lm[0];N[0]=0
 for d in range(1,13):
  try:
   o=sorted(lm,key=lambda m:-sc[m]);bs=-999999
   for mv in o:
    z=ap(b,mv);r=-ab(b,1-s,d-1,-999999,999999,0 if abs(mv[-1]//4-mv[0]//4)==2 or len(mv)>2 else nc+1,1);un(b,mv,z)
    sc[mv]=r
    if r>bs:bs=r;best=mv
  except O:break
 return "".join(sq(i)for i in best)
def post(p,bo):
 q=u.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 with u.urlopen(q)as r:return json.load(r)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  mv=choose(g["position"],g["legal_moves"])
  g=post("/move",{"game":g["game"],"move":mv})

