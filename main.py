import json,os,urllib.request as R
M=100000
P=[];K=[];S=[];J=[];D=[]
for s in range(32):
 r=s//4;f=s%4*2+r%2;m=[0,0,2,4,7,11,16,0][r]+3*(2<=r<=5 and 2<=f<=5)-(f in(0,7))
 if r==0:m+=8*(f in(2,6))+4*(f==4)
 P.append(m);K.append(3*(min(f,7-f)+min(r,7-r))-6)
 m=0
 for d,e in((1,1),(1,-1),(-1,1),(-1,-1)):
  a,b=r+d,f+e
  t=a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 and(a+b)%2==0 else -1
  S.append(t)
  if t>=0:m|=1<<t
  a,b=r+2*d,f+2*e
  J.append(a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 and(a+b)%2==0 else -1)
 D.append(m)
W=(0xF0000000,15)
T={};N=[0,0]
LIM=12000
def x(s):
 f=ord(s[0])-97;r=int(s[1])-1
 return r*4+(f-r%2)//2
def p(s):
 a=s.split();B=C=0;G=0
 for i,h in enumerate(a[0]):
  if h!='.':
   o=1<<i
   if h in'bB':B|=o
   else:C|=o
   if h.isupper():G|=o
 return B,C,G,0 if a[1]=='b' else 1,int(a[2])
def g(B,C,G,y):
 u=(B,C)[y];t=(C,B)[y];o=B|C;m=[];c=[];m2=[];c2=[]
 f=2*y;w=W[y]
 def j(a,s,k,d0,d1,o,t,q):
  y2=0
  for d in range(d0,d1+1):
   l=J[s*4+d]
   if l<0 or(o>>l)&1:continue
   v=S[s*4+d]
   if not(t>>v)&1:continue
   y2=1;e=q|1<<v
   if not k and(w>>l)&1:m.append(a|l<<5|1024);c.append(e)
   else:j(a,l,k,d0,d1,o^1<<v,t^1<<v,e)
  if not y2 and q:m.append(a|s<<5);c.append(q)
 z=u
 while z:
  s=(z&-z).bit_length()-1;z&=z-1
  k=(G>>s)&1;d0=0 if k else f;d1=3 if k else f+1;n0=len(m)
  if t&D[s]:j(s,s,k,d0,d1,o^1<<s,t,0)
  if len(m)==n0:
   for d in range(d0,d1+1):
    e=S[s*4+d]
    if e>=0 and not(o>>e)&1:m2.append(s|e<<5|(1024 if not k and(w>>e)&1 else 0));c2.append(0)
 return(m,c)if m else(m2,c2)
def v(X,G,w):
 m=q=0;z=X
 while z:
  s=(z&-z).bit_length()-1;z&=z-1
  t=31-s if w else s
  if(G>>s)&1:m+=130;q+=K[t]
  else:m+=100;q+=P[t]
 return m,q
def A(B,C,G,y,v,c):
 f=v&31;t=v>>5&31;k=(G>>f)&1
 if y==0:B=(B^1<<f)|1<<t;C&=~c
 else:C=(C^1<<f)|1<<t;B&=~c
 G&=~c
 if k:G=G^1<<f|1<<t
 elif(v>>10)&1:G|=1<<t
 return B,C,G
E=Exception
def s(B,C,G,y,q,F,d,a,b,n):
 N[0]+=1
 if N[0]>LIM:raise E
 if q>=40:return 0
 mv,cv=g(B,C,G,y)
 if not mv:return -M+n
 if F>=400:return 0
 if d<=0 and not cv[0]:
  a,b=v(B,G,0);c,d=v(C,G,1);m=a-c;z=m+b-d+int(m*(24-(B|C).bit_count())/96);return z if y==0 else -z
 d=max(d,0)
 k=B|C<<32|G<<64|y<<96|q<<97
 X=T.get(k);t=-1;u=0
 if X and X[0]>=d and abs(X[1])<=M-500:
  z,f=X[1],X[2]
  if f==1:return z
  if f==2 and z>=b:return z
  if f==3 and z<=a:return z
 if X:t,u=X[3],X[4]
 R=[]
 for i,vv in enumerate(mv):
  cc=cv[i];z=0
  if vv==t and cc==u:z=1<<30
  elif cc:z=(1<<29)+cc.bit_count()*8+(cc&G).bit_count()*4+(vv>>10&1)
  elif(vv>>10)&1:z=1<<28
  R.append((-z,i))
 R.sort()
 a0=a;B2=-M-1;Mv=mv[R[0][1]];Mc=cv[R[0][1]]
 for _,i in R:
  vv=mv[i];cc=cv[i]
  z=-s(*A(B,C,G,y,vv,cc),y^1,0 if cc else q+1,F+1,d-1,-b,-a,n+1)
  if z>B2:B2=z;Mv=vv;Mc=cc
  a=max(a,z)
  if a>=b:break
 if abs(B2)<=M-500:T[k]=(d,B2,3 if B2<=a0 else 2 if B2>=b else 1,Mv,Mc)
 return B2
def r(B,C,G,y,q,F):
 global LIM
 LIM=12000 if N[1]<2.5e6 else 8000 if N[1]<4e6 else 5000 if N[1]<5e6 else 3000
 mv,cv=g(B,C,G,y)
 if len(mv)==1:return mv[0],cv[0]
 o=list(range(len(mv)));bm=mv[0];bc=cv[0]
 for d in range(1,17):
  N[0]=0;S2=[]
  try:
   for i in o:
    vv=mv[i];cc=cv[i]
    S2.append((-s(*A(B,C,G,y,vv,cc),y^1,0 if cc else q+1,F+1,d-1,-M-1,M+1,1),i))
   S2.sort(key=lambda z:-z[0])
   o=[i for _,i in S2];bm=mv[o[0]];bc=cv[o[0]];N[1]+=N[0]
   if S2[0][0]>=M-100:break
  except E:
   N[1]+=N[0];break
 return bm,bc
def Q(v,cc,lg):
 f=v&31;t=v>>5&31
 for s2 in lg:
  pa=[x(s2[i:i+2]) for i in range(0,len(s2),2)]
  if pa[0]!=f or pa[-1]!=t:continue
  cm=0
  for k in range(len(pa)-1):
   for d in range(4):
    if J[pa[k]*4+d]==pa[k+1]:cm|=1<<S[pa[k]*4+d]
  if cm==cc:return s2
 return lg[0]
def Y(a,b):
 return json.load(R.urlopen(R.Request(os.environ["MAKEFUN_ENV_URL"]+a,data=json.dumps(b).encode(),headers={"Content-Type":"application/json"})))
while 1:
 g2=Y("/game",{})
 if g2["status"]=="done":break
 T={}
 while g2["status"]=="your_move":
  B,C,G,y,q=p(g2["position"]);lg=g2["legal_moves"]
  if len(lg)==1:mv=lg[0]
  else:
   bm,bc=r(B,C,G,y,q,g2["plies"]);mv=Q(bm,bc,lg)
  g2=Y("/move",{"game":g2["game"],"move":mv})
