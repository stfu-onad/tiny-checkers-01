import json,os
import urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
S=[-1]*128;J=[-1]*128
for s in range(32):
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r=s//4+a;f=(s&3)*2+(s//4&1)+b
  if 0<=r<8 and 0<=f<8:S[s*4+d]=r*4+f//2
  r+=a;f+=b
  if 0<=r<8 and 0<=f<8:J[s*4+d]=r*4+f//2
W=tuple((0,0,2,4,7,11,16,0)[s//4]+3*(2<=s//4<=5 and 2<=(s&3)*2+(s//4&1)<=5) for s in range(32))
Y={}
def H(a,s,z,f,l,o,t,p,r,M,C):
 y=0
 for d in range(f,l+1):
  v=J[s*4+d]
  if v<0 or o>>v&1:continue
  m=S[s*4+d]
  if not t>>m&1:continue
  y=1;q=p|1<<m
  if not z and r>>v&1:M.append(a|v<<5|1024);C.append(q)
  else:H(a,v,z,f,l,o^1<<m,t^1<<m,q,r,M,C)
 if not y and p:M.append(a|s<<5);C.append(p)
def G(b,w,k,d):
 u=(b,w)[d];t=(w,b)[d];o=b|w;r=(15<<28,15)[d];g=(0,2)[d]
 M=[];C=[];x=u
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y;z=(k>>s)&1
  H(s,s,z,g*(1-z),3 if z else g+1,o^y,t,0,r,M,C)
 if M:return M,C
 x=u
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y;z=(k>>s)&1
  a=g*(1-z);e=3 if z else g+1
  for n in range(a,e+1):
   v=S[s*4+n]
   if v>=0 and not o>>v&1:M.append(s|v<<5|((not z and r>>v&1)<<10));C.append(0)
 return M,C
def E(b,w,k,d):
 m=0;p=0;x=b
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y
  if k>>s&1:m+=140
  else:m+=100;p+=W[s]
 x=w
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y
  if k>>s&1:m-=140
  else:m-=100;p-=W[31-s]
 n=bin(b|w).count("1")
 v=m+p+m*(24-n)//96
 return v*(1-2*d)
class T:
 def __init__(s,b,w,k,d,q):
  s.b=b;s.w=w;s.k=k;s.d=d;s.q=q;s.n=s.l=s.a=0;s.t=Y
 def V(s,D,A,B,y):
  s.n+=1
  if s.l and s.n>=s.l:s.a=1;return 0
  if s.q>=40:return 0
  M,C=G(s.b,s.w,s.k,s.d)
  if not M:return -100000+y
  if y>=128 or D<=0 and not C[0]:return E(s.b,s.w,s.k,s.d)
  z=(s.b,s.w,s.k,s.d,s.q);e=s.t.get(z);m1=-1;c1=0
  if e:
   m1,c1=e[3],e[4]
   if e[0]>=D:
    g=e[1];g=g-y if g>99800 else g+y if g<-99800 else g
    if e[2]==1 or e[2]==2 and g>=B or e[2]==3 and g<=A:return g
  L=sorted(zip(M,C),key=lambda q:1<<30 if q[0]==m1 and q[1]==c1 else 1<<29|bin(q[1]).count("1")*16 if q[1] else 1<<28 if q[0]>>10&1 else 0,reverse=True)
  A0=A;B2=-100001;f2,g2=L[0]
  for j,c in L:
   g=-s.X(j,c,D,A,B,y)
   if s.a:return 0
   if g>B2:B2=g;f2=j;g2=c
   if g>A:A=g
   if A>=B:break
  F=3 if B2<=A0 else 2 if B2>=B else 1
  t=B2+(y if B2>99800 else -y if B2<-99800 else 0)
  s.t[z]=(D,t,F,f2,g2)
  return B2
 def X(s,j,c,D,A,B,y):
  f=j&31;t=j>>5&31;u=s.b,s.w,s.k,s.d,s.q;B0,W0,K0,D0,Q0=u
  z=K0>>f&1
  if D0==0:s.b=B0^1<<f|1<<t;s.w=W0&~c
  else:s.w=W0^1<<f|1<<t;s.b=B0&~c
  s.k=K0&~c
  if z:s.k^=1<<f|1<<t
  elif j>>10&1:s.k|=1<<t
  s.d^=1;s.q=0 if c else Q0+1
  g=s.V(D-1,-B,-A,y+1)
  s.b,s.w,s.k,s.d,s.q=u
  return g
 def R(s,N):
  M,C=G(s.b,s.w,s.k,s.d)
  if len(M)==1:return M[0],C[0]
  if len(s.t)>250000:s.t.clear()
  O=list(range(len(M)));Z=[0]*len(M);F=(M[0],C[0]);s.n=0
  for D in range(1,17):
   s.l=N*(D>1);s.a=0;A=-100001
   for j in O:
    g=-s.X(M[j],C[j],D,A,100001,0)
    if s.a:break
    Z[j]=g
    if g>A:A=g
   if s.a:break
   O.sort(key=Z.__getitem__,reverse=True)
   F=(M[O[0]],C[O[0]])
   if Z[O[0]]>99800:break
  return F
def A(s,t,c,z,d,o,p):
 if s==t and not c:return p
 a=2*(not z and d);e=1+2*(z or d);r=(15<<28,15)[d]
 for n in range(a,e+1):
  v=J[s*4+n]
  if v<0 or o>>v&1:continue
  m=S[s*4+n]
  if not c>>m&1:continue
  if not z and r>>v&1:
   if v==t and not c^1<<m:return p+[v]
  else:
   q=A(v,t,c^1<<m,z,d,o^1<<m,p+[v])
   if q:return q
 return None
def P(a,b):
 return json.load(u.urlopen(u.Request(U+a,data=json.dumps(b).encode(),headers={"content-type":"application/json"})))
N=lambda s:"abcdefgh"[(s&3)*2+(s//4&1)]+str(s//4+1)
g={"status":""}
while g["status"]!="done":
 g=P("/game",{})
 while g["status"]=="your_move":
  s,d,q=g["position"].split();d=d=="w"
  b=w=k=0
  for i,ch in enumerate(s):
   if ch!=".":
    v=1<<i
    if ch in"bB":b|=v
    else:w|=v
    if ch.isupper():k|=v
  e=T(b,w,k,d,int(q));m,c=e.R(12000)
  f=m&31;t=m>>5&31
  if c:
   pa=A(f,t,c,(k>>f)&1,d,(b|w)^1<<f,[f])
   mv="".join(N(x) for x in pa) if pa else ""
  else:mv=N(f)+N(t)
  if not mv:mv=g["legal_moves"][0]
  g=P("/move",{"game":g["game"],"move":mv})
