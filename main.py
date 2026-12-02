import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh";R=[i//4 for i in range(32)];C=[(i%4)*2+R[i]%2 for i in range(32)]
ST=[-1]*128;JU=[-1]*128
for s in range(32):
 for d,(dr,df) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r,f=R[s]+dr,C[s]+df
  if 0<=r<8 and 0<=f<8:ST[s*4+d]=r*4+f//2
  r,f=R[s]+2*dr,C[s]+2*df
  if 0<=r<8 and 0<=f<8:JU[s*4+d]=r*4+f//2
CR=[15<<28,15]
MP=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
KP=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
N=20000;TT={};KL=[0]*64
nodes=0
class A(Exception):pass
def ck():
 global nodes;nodes+=1
 if nodes>N:raise A
def ev(b,w,k,sd):
 m=p=n=0
 for x,sg in ((b,1),(w,-1)):
  while x:
   s=(x&-x).bit_length()-1;x&=x-1;n+=1
   if k>>s&1:m+=130*sg;p+=KP[s]*sg if sg>0 else -KP[31-s]
   else:m+=100*sg;p+=MP[s]*sg if sg>0 else -MP[31-s]
 v=m+p+int(m*(24-n)/96)
 return v if sd==0 else -v
def gen(b,w,k,sd,co=0):
 us=b if sd==0 else w;th=w if sd==0 else b;oc=b|w;mv=[];ds=range(sd*2,sd*2+2);u2=us
 while u2:
  t=(u2&-u2).bit_length()-1;u2&=u2-1
  kg=k>>t&1;dd=range(4) if kg else ds
  _jp(t,t,kg,dd,oc&~(1<<t),th,0,CR[sd],mv,(t,))
 if mv or co:return mv
 u2=us
 while u2:
  t=(u2&-u2).bit_length()-1;u2&=u2-1
  kg=k>>t&1;dd=range(4) if kg else ds
  for d in dd:
   to=ST[t*4+d]
   if to>=0 and not oc>>to&1:mv.append((t,to,0,not kg and CR[sd]>>to&1,(t,to)))
 return mv
def _jp(s0,sq,kg,dd,oc,th,tk,cr,mv,pa):
 a=0
 for d in dd:
  ld=JU[sq*4+d]
  if ld<0 or oc>>ld&1:continue
  mid=ST[sq*4+d]
  if not th>>mid&1:continue
  a=1;t=tk|1<<mid
  if not kg and cr>>ld&1:mv.append((s0,ld,t,1,pa+(ld,)))
  else:_jp(s0,ld,kg,dd,oc&~(1<<mid),th&~(1<<mid),t,cr,mv,pa+(ld,))
 if not a and tk:mv.append((s0,sq,tk,0,pa))
def mk(b,w,k,sd,m):
 f,t,c,cr,_=m;fb=1<<f;tb=1<<t
 if sd==0:b^=fb|tb;w&=~c
 else:w^=fb|tb;b&=~c
 k&=~c
 if cr:k|=tb
 elif k&fb:k^=fb|tb
 return b,w,k
def qs(b,w,k,sd,al,be,q,pl):
 ck()
 if q>=40:return 0
 v=ev(b,w,k,sd)
 if v>=be:return be
 if v>al:al=v
 ms=gen(b,w,k,sd,1)
 if not ms:return al
 ms.sort(key=lambda m:-m[2].bit_count())
 for m in ms:
  nb,nw,nk=mk(b,w,k,sd,m)
  s=-qs(nb,nw,nk,1-sd,-be,-al,0 if m[2] else q+1,pl+1)
  if s>=be:return be
  if s>al:al=s
 return al
def ab(b,w,k,sd,dp,al,be,q,pl):
 ck()
 if q>=40:return 0
 if dp<=0:return qs(b,w,k,sd,al,be,q,pl)
 key=(b,w,k,sd);e=TT.get(key)
 if e and e[0]>=dp:
  _,fl,v,bm=e
  if fl==0:return v
  if fl==1 and v>=be:return v
  if fl==2 and v<=al:return v
 ms=gen(b,w,k,sd)
 if not ms:return -100000+pl
 _ord(ms,sd,pl,e[3] if e else 0)
 a0=al;bm=0
 for i,m in enumerate(ms):
  nb,nw,nk=mk(b,w,k,sd,m)
  if i:
   s=-ab(nb,nw,nk,1-sd,dp-1,-al-1,-al,0 if m[2] else q+1,pl+1)
   if al<s<be:s=-ab(nb,nw,nk,1-sd,dp-1,-be,-al,0 if m[2] else q+1,pl+1)
  else:s=-ab(nb,nw,nk,1-sd,dp-1,-be,-al,0 if m[2] else q+1,pl+1)
  if s>=be:
   if not m[2]:
    KL[pl]=m[0]<<5|m[1]
   TT[key]=(dp,1,be,0);return be
  if s>al:al=s;bm=m[0]<<5|m[1]
 TT[key]=(dp,0 if al>a0 else 2,al,bm)
 return al
def _ord(ms,sd,pl,ttm):
 ms.sort(key=lambda m:100000*(m[0]<<5|m[1]==ttm)+(m[2] and 1000+100*m[2].bit_count())+500*m[3]+400*(KL[pl]==m[0]<<5|m[1]),reverse=True)
def root(b,w,k,sd,q):
 global nodes
 ms=gen(b,w,k,sd)
 if len(ms)==1:return ms[0]
 best=ms[0]
 for dp in range(1,17):
  nodes=0
  try:
   cur=None;al=-10**9;_ord(ms,sd,0,best[0]<<5|best[1])
   for m in ms:
    nb,nw,nk=mk(b,w,k,sd,m)
    s=-ab(nb,nw,nk,1-sd,dp-1,-10**9,-al,0 if m[2] else q+1,1)
    if s>al:al=s;cur=m
   best=cur
  except A:break
 return best
def post(p,body):
 r=u.Request(E+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:return json.load(u.urlopen(r))
 except Exception as e:raise SystemExit(f"{p}: {e}")
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  f=g["position"].split();b=w=k=0
  for i,c in enumerate(f[0]):
   if c in "bB":b|=1<<i
   elif c in "wW":w|=1<<i
   if c in "BW":k|=1<<i
  mv=root(b,w,k,f[1]=='w',int(f[2]))
  g=post("/move",{"game":g["game"],"move":"".join(F[C[s]]+str(R[s]+1) for s in mv[4])})
