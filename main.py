# checkers
import json,os,sys,urllib.request as r
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
R=[i//4 for i in range(32)];F=[(i%4)*2+(i//4)%2 for i in range(32)]
nm=lambda s:"abcdefgh"[F[s]]+str(R[s]+1)
D=[(1,-1),(1,1),(-1,-1),(-1,1)];S=[[-1]*4 for _ in range(32)];J=[[-1]*4 for _ in range(32)]
for s in range(32):
 for d,(a,b) in enumerate(D):
  x,y=R[s]+a,F[s]+b
  if 0<=x<8 and 0<=y<8:S[s][d]=x*4+y//2
  x,y=R[s]+2*a,F[s]+2*b
  if 0<=x<8 and 0<=y<8:J[s][d]=x*4+y//2
A=[0,0,2,4,7,11,16,0];M=[0]*32;K=[0]*32
for s in range(32):
 x,y=R[s],F[s];v=A[x]
 if 2<=x<=5 and 2<=y<=5:v+=3
 if y in(0,7):v-=1
 if x==0:v+=8 if y in(2,6) else 4 if y==4 else 0
 M[s]=v;K[s]=3*(min(y,7-y)+min(x,7-x))-6
def P(p):
 t=p.split();b=[0]*4
 for i,c in enumerate(t[0]):
  if c!='.':b['bBwW'.index(c)]|=1<<i
 return b,0 if t[1]=='b' else 1,int(t[2])
def G(b,s):
 C=[]
 def rec(q,z,k,p,n):
  f=0
  for d in(range(4) if k else range(2) if s==0 else range(2,4)):
   m=S[z][d];l=J[z][d]
   if m<0 or l<0:continue
   e=(q[2]|q[3]) if s==0 else(q[0]|q[1])
   if not e>>m&1:continue
   if(q[0]|q[1]|q[2]|q[3])>>l&1:continue
   f=1;w=list(q)
   if s==0:w[2]&=~(1<<m);w[3]&=~(1<<m);w[1 if k else 0]&=~(1<<z)
   else:w[0]&=~(1<<m);w[1]&=~(1<<m);w[3 if k else 2]&=~(1<<z)
   c=(not k)and R[l]==7-7*s
   if c:
    w[1 if s==0 else 3]|=1<<l;C.append((tuple(w),p+(l,),n+1))
   else:
    w[(1 if s==0 else 3)if k else(0 if s==0 else 2)]|=1<<l;rec(w,l,k,p+(l,),n+1)
  if not f and n:C.append((tuple(q),p,n))
 o=(b[0],b[1]) if s==0 else(b[2],b[3])
 for k in(0,1):
  x=o[k]
  while x:
   y=x&-x;z=y.bit_length()-1;x^=y;rec(list(b),z,bool(k),(z,),0)
 if C:return C
 v=[]
 for k in(0,1):
  x=o[k]
  while x:
   y=x&-x;z=y.bit_length()-1;x^=y
   for d in(range(4) if k else range(2) if s==0 else range(2,4)):
    t=S[z][d]
    if t>=0 and not(b[0]|b[1]|b[2]|b[3])>>t&1:
     w=list(b);c=(not k)and R[t]==7-7*s
     if s==0:w[1 if k else 0]&=~(1<<z);w[1 if k or c else 0]|=1<<t
     else:w[3 if k else 2]&=~(1<<z);w[3 if k or c else 2]|=1<<t
     v.append((tuple(w),(z,t),0))
 return v
def E(b,s):
 m=p=0;n=0
 for i,bb in enumerate(b):
  x=bb
  while x:
   y=x&-x;z=y.bit_length()-1;x^=y;n+=1
   if i<2:m+=130 if i else 100;p+=K[z] if i else M[z]
   else:
    if i==3:m-=130;p-=K[31-z]
    else:m-=100;p-=M[31-z]
 v=m+p+abs(m*(24-n))//96*(1 if m>=0 else-1)
 return v if s==0 else-v
N=[0];T={};KL={};H={}
TO=ValueError
def S_(b,s,d,a,e,y,q):
 N[0]+=1
 if N[0]>14000:raise TO
 if q>=40:return 0
 v=G(b,s)
 if not v:return-100000+y
 c=v[0][2]>0
 if d<=0 and not c:return E(b,s)
 k=(tuple(b),s,q);t=T.get(k);tm=None
 if t:
  tm=t[3]
  if t[0]>=d:
   z=t[1]
   if t[2]==1:return z
   if t[2]==2 and z>=e:return z
   if t[2]==3 and z<=a:return z
 def o(m):
  p=m[1]
  if tm and p==tm:return(0,0)
  if m[2]:return(1,-m[2])
  if R[p[-1]]==7-7*s:return(2,0)
  if KL.get((y,p[0],p[-1])):return(3,0)
  return(4,-H.get((s,p[0],p[-1]),0))
 v.sort(key=o);a0=a;bs=-100000;bm=None
 for m in v:
  w=-S_(list(m[0]),1-s,d-1,-e,-a,y+1,0 if m[2] else q+1)
  if w>bs:bs=w;bm=m[1]
  if bs>a:a=bs
  if a>=e:
   if not m[2]:KL[(y,m[1][0],m[1][-1])]=1;H[(s,m[1][0],m[1][-1])]=H.get((s,m[1][0],m[1][-1]),0)+d*d
   break
 f=3 if bs<=a0 else 2 if bs>=e else 1
 T[k]=(d,bs,f,bm);return bs
def C_(p,L):
 if len(L)==1:return L[0]
 b,s,q=P(p);v=G(b,s);y={''.join(nm(x) for x in m[1]):m for m in v}
 if set(y)!=set(L):return L[0]
 N[0]=0;T.clear();KL.clear();H.clear();bs=None
 try:
  for d in range(1,12):
   a,e=-100000,100000;cur=None;cv=-100000
   t=T.get((tuple(b),s,q))
   v.sort(key=lambda m:(m[1]!=t[3] if t else 1,-m[2]))
   for m in v:
    w=-S_(list(m[0]),1-s,d-1,-e,-a,1,0 if m[2] else q+1)
    if w>cv:cv=w;cur=m
    if cv>a:a=cv
   bs=cur
 except TO:pass
 return ''.join(nm(x) for x in bs[1]) if bs else L[0]
def post(p,x):
 try:return json.load(r.urlopen(r.Request(U+p,json.dumps(x).encode(),{'content-type':'application/json'})))
 except Exception as e:sys.exit(f"{p}: {e}")
while 1:
 g=post('/game',{})
 if g['status']=='done':break
 while g['status']=='your_move':g=post('/move',{'game':g['game'],'move':C_(g['position'],g['legal_moves'])})
