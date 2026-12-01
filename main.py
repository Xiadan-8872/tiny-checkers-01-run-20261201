import os,json,urllib.request as R
M=100000
N=8000
DR=(1,1,-1,-1);DF=(-1,1,-1,1)
S=[[-1]*4 for _ in range(32)];J=[[-1]*4 for _ in range(32)];P=[0]*32;Q=[0]*32
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 for d in range(4):
  a=r+DR[d];b=f+DF[d]
  if 0<=a<8 and 0<=b<8:S[q][d]=a*4+(b>>1)
  c=a+DR[d];e=b+DF[d]
  if 0<=c<8 and 0<=e<8:J[q][d]=c*4+(e>>1)
 m=(0,0,2,4,7,11,16,0)[r]+3*(2<=r<=5 and 2<=f<=5)-(f in(0,7))+(8 if r==0 and f in(2,6)else 4 if r==0 and f==4 else 0)
 P[q]=m;Q[q]=3*(min(f,7-f)+min(r,7-r))-6
C=(15<<28,15)
def b(m):
 while m:
  x=m&-m;yield x.bit_length()-1;m^=x
def k(m,K):return(-(100*m[2].bit_count()+30*(m[2]&K).bit_count()),-m[3],m[0],m[1])
def W(v,s,q,k,a,o,t,n,c):
 j=False
 for d in a:
  l=J[q][d]
  if l<0 or o>>l&1:continue
  m=S[q][d]
  if not t>>m&1:continue
  j=True;w=n|1<<m
  if not k and c>>l&1:v.append((s,l,w,1))
  else:W(v,s,l,k,a,o&~(1<<m),t&~(1<<m),w,c)
 if not j and n:v.append((s,q,n,0))
def G(B,Wd,K,s):
 u=B if s==0 else Wd;t=Wd if s==0 else B;o=B|Wd;c=C[s];a=(0,1)if s==0 else(2,3);v=[]
 for q in b(u):
  k=K>>q&1;W(v,q,q,k,range(4)if k else a,o^(1<<q),t,0,c)
 if v:return v
 for q in b(u):
  k=K>>q&1
  for d in(range(4)if k else a):
   z=S[q][d]
   if z>=0 and not o>>z&1:v.append((q,z,0,1 if not k and c>>z&1 else 0))
 return v
def V(B,Wd,K,s,m):
 f,t,n,w=m[:4]
 if s==0:B^=1<<f|1<<t;Wd&=~n
 else:Wd^=1<<f|1<<t;B&=~n
 if w or K>>f&1:K=K&~(1<<f)|1<<t
 else:K&=~(1<<f)
 return B,Wd,K&~n
def E(B,Wd,K,s):
 a=z=0
 for m,g in((B,1),(Wd,-1)):
  while m:
   x=m&-m;q=x.bit_length()-1;m^=x;v=31-q if g<0 else q
   if K>>q&1:a+=130*g;z+=Q[v]*g
   else:a+=100*g;z+=P[v]*g
 n=(B|Wd).bit_count();t=int(a*(24-n)/96)
 y=a+z+t
 return y if s==0 else -y
class X(Exception):pass
class T:
 def __init__(s):s.n=0;s.t={};s.k=[[0,0]for _ in range(160)];s.h=[0]*2048
 def f(s,B,Wd,K,d,q,e,a,p,pl):
  s.n+=1
  if s.n>N:raise X
  if q>=40 or pl>=128:return 0 if q>=40 else E(B,Wd,K,d)
  v=G(B,Wd,K,d)
  if not v:return -M+pl
  c=v[0][2]!=0
  if e<=0 and not c:return E(B,Wd,K,d)
  y=(B,Wd,K,d,q);o=s.t.get(y);g=None
  if o and o[1]>=e:
   r=o[0]
   if r>M-1000:r-=pl
   elif r<-M+1000:r+=pl
   if o[2]==0:return r
   if o[2]==1 and r>=p:return r
   if o[2]==2 and r<=a:return r
  if o:g=o[3]
  L=s.k[pl]
  v.sort(key=lambda m:(0 if m==g else 1,)+k(m,K)[:2]+(0 if m in L else 1,-s.h[d*1024+m[0]+(m[1]<<5)])+k(m,K)[2:])
  w=-M-1;Wm=v[0];a0=a
  for m in v:
   B2,W2,K2=V(B,Wd,K,d,m)
   r=-s.f(B2,W2,K2,1-d,0 if m[2] else q+1,e-1,-p,-a,pl+1)
   if r>w:w=r;Wm=m
   if r>a:a=r
   if a>=p:
    if not m[2] and not m[3]:
     L=s.k[pl]
     if m!=L[0]:L[1]=L[0];L[0]=m
     s.h[d*1024+m[0]+(m[1]<<5)]+=e*e+1
    break
  F=0 if w>a0 and w<p else(1 if w>=p else 2);r=w
  if r>M-1000:r+=pl
  elif r<-M+1000:r-=pl
  s.t[y]=(r,e,F,Wm)
  return w
 def r(s,B,Wd,K,d,q,l):
  if len(l)==1:return l[0]
  o=sorted(l,key=lambda m:k(m,K))
  for e in range(12):
   a=~M;U=[]
   try:
    for i,m in enumerate(o):
     A=V(B,Wd,K,d,m)+(1-d,0 if m[2] else q+1,e,~M)
     r=-s.f(*A,-a,1)
     if r>=a and i:r=-s.f(*A,M+1,1)
     U.append((r,m))
     if r>a:a=r
   except X:break
   U.sort(key=lambda t:(-t[0],t[1][0],t[1][1]));o=[m for _,m in U]
  return o[0]
def p(s):
 h=[(int(r)-1)*4+((ord(f)-97)>>1)for f,r in zip(s[::2],s[1::2])]
 c=0
 for a,z in zip(h,h[1:]):
  ra,fa=a>>2,(a&3)*2+((a>>2)&1);rb,fb=z>>2,(z&3)*2+((z>>2)&1)
  if abs(rb-ra)==2:c|=1<<((ra+rb)//2*4+((fa+fb)//2>>1))
 return h[0],h[-1],c
def Y(B,Wd,K,s,q,L):
 l=[]
 for x in L:
  f,t,c=p(x)
  l.append((f,t,c,1 if not K>>f&1 and C[s]>>t&1 else 0,x))
 return T().r(B,Wd,K,s,q,l)[4]
def Z(t):
 s,d,q=t.split();B=Wd=K=0
 for i,ch in enumerate(s[:32]):
  if ch!='.':
   v=1<<i
   if ch in'bB':B|=v
   else:Wd|=v
   if ch.isupper():K|=v
 return B,Wd,K,0 if d=='b' else 1,int(q)
if __name__=="__main__":
 U=os.environ["MAKEFUN_ENV_URL"]
 def O(P,D):
  return json.load(R.urlopen(R.Request(U+P,data=json.dumps(D).encode())))
 while(g:=O("/game",{}))["status"]!="done":
  while g["status"]=="your_move":
   B,Wd,K,s,q=Z(g["position"])
   g=O("/move",{"game":g["game"],"move":Y(B,Wd,K,s,q,g["legal_moves"])})
