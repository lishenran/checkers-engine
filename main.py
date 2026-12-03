import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
A=0x0101010101010101
H=0x8080808080808080
U=(1<<64)-1
T=100000
N=[0]
B=10000
TT={}
HI=[0]*4096
class X(Exception):pass
def post(p,b):
 r=u.Request(E+p,json.dumps(b).encode(),{"content-type":"application/json"})
 with u.urlopen(r) as s:return json.load(s)
def ps(p):
 b=[0,0,0,0]
 t=p.split()
 for i,c in enumerate(t[0]):
  if c!='.':
   b["bBwW".index(c)]|=1<<((i//4)*8+(i%4)*2+(i//4)%2)
 return b,t[1]=='b'
def C(x):
 return 3-abs(2*x-7)//2
PM=tuple((s>>3)*6+C(s&7)*2 for s in range(64))
PK=tuple(C(s&7)*4+C(s>>3)*2 for s in range(64))
def ev(P,bl):
 s=0
 for i,(v,t) in enumerate(((100,PM),(300,PK),(-100,PM),(-300,PK))):
  b=P[i]
  while b:
   l=(b&-b).bit_length()-1
   b&=b-1
   s+=v+t[l^(i//2*56)]*(i<2 or-1)
 if (P[0]|P[1]|P[2]|P[3]).bit_count()<9:
  s=s*3//2
 return s+3 if bl else 3-s
def jmp(b,bl,s,kg,cm,ck,pth,a):
 o=0 if bl else 2
 E=b[o^2]|b[o^3]
 O=E|b[o]|b[o+1]
 f=False
 r=s>>3
 q=s&7
 for t in ((7,9,-7,-9) if kg else ((7,9) if bl else (-7,-9))):
  if t>0 and r>5 or t<0 and r<2 or t in(7,-9) and q<2 or t in(9,-7) and q>5:
   continue
  m=s+t
  n=s+2*t
  if (E>>m)&1 and not (O>>n)&1:
   f=True
   cb=1<<m
   ci=o^2 if (b[o^2]>>m)&1 else o^3
   c2=(cm|cb,ck) if ci==o^2 else (cm,ck|cb)
   pr=0 if kg else (n>>3)==(7 if bl else 0)
   l=list(b)
   if kg:
    l[o+1]^=(1<<s)|(1<<n)
   elif pr:
    l[o]^=1<<s
    l[o+1]^=1<<n
   else:
    l[o]^=(1<<s)|(1<<n)
   l[ci]^=cb
   nb=tuple(l)
   if pr or not jmp(nb,bl,n,kg,c2[0],c2[1],pth+(n,),a):
    a.append((pth+(n,),c2[0],c2[1],pr,kg))
 return f
def cap(P,bl):
 a=[]
 for i in ((0,1) if bl else (2,3)):
  b=P[i]
  while b:
   s=(b&-b).bit_length()-1
   b&=b-1
   jmp(tuple(P),bl,s,i&1,0,0,(s,),a)
 return a
def st(B,kg,Y,pr,a):
 for d in ((7,9,-7,-9) if kg else ((7,9) if pr else (-7,-9))):
  ms=~A if d in (7,-9) else ~H
  t=(((B&ms)<<d)&Y) if d>0 else (((B&ms)>>-d)&Y)
  while t:
   n=(t&-t).bit_length()-1
   t&=t-1
   f=n-d
   a.append(((f,n),0,0,1 if (n>>3)==pr else 0,kg))
def gen(P,bl):
 a=cap(P,bl)
 if a:
  return a
 M=P[0] if bl else P[2]
 K=P[1] if bl else P[3]
 Y=~(P[0]|P[1]|P[2]|P[3])&U
 st(M,0,Y,7 if bl else 0,a)
 st(K,1,Y,-1,a)
 return a
def ap(P,bl,m):
 p,cm,ck,pr,kg=m
 o=0 if bl else 2
 f=p[0]
 t=p[-1]
 if kg:
  P[o+1]^=(1<<f)|(1<<t)
 elif pr:
  P[o]^=1<<f
  P[o+1]^=1<<t
 else:
  P[o]^=(1<<f)|(1<<t)
 P[o^2]^=cm
 P[o^3]^=ck
def od(ms,bm):
 ms.sort(key=lambda m:(1000000 if bm and m[0][0]==bm[0] and m[0][-1]==bm[1] else 0)+(m[1]|m[2]).bit_count()*100+m[3]*5000+HI[m[0][0]*64+m[0][-1]],reverse=True)
 return ms
def qs(P,bl,a,b,pl):
 N[0]+=1
 if N[0]>B:
  raise X
 s=ev(P,bl)
 if s>=b:
  return b
 if s>a:
  a=s
 if not (P[0]|P[1] if bl else P[2]|P[3]):
  return -T+pl
 for m in od(cap(P,bl),None):
  ap(P,bl,m)
  s=-qs(P,not bl,-b,-a,pl+1)
  ap(P,bl,m)
  if s>=b:
   return b
  if s>a:
   a=s
 return a
def sr(P,bl,d,a,b,pl):
 N[0]+=1
 if N[0]>B:
  raise X
 if d<=0:
  return qs(P,bl,a,b,pl)
 k=P[0]|P[1]<<64|P[2]<<128|P[3]<<192|bl<<256
 e=TT.get(k)
 bm=e[3] if e and e[0]>=d else None
 if e and e[0]>=d and(e[2]==0 or(e[2]==1 and e[1]>=b)):
  return e[1]
 ms=gen(P,bl)
 if not ms:
  return -T+pl
 ao=a
 v=-T
 bf=None
 for m in od(ms,bm):
  ap(P,bl,m)
  s=-sr(P,not bl,d-1,-b,-a,pl+1)
  ap(P,bl,m)
  if s>v:
   v=s
   bf=m
  if s>=b:
   HI[m[0][0]*64+m[0][-1]]+=d*d
   if abs(v)<T-100:
    TT[k]=(d,v,1,bf)
   return v
  if s>a:
   a=s
 if abs(v)<T-100 and v>ao:
  TT[k]=(d,v,0,bf)
 return v
def ch(P,bl):
 ms=gen(P,bl)
 if len(ms)==1:
  return ms[0]
 if len(TT)>3e5:
  TT.clear()
 N[0]=0
 bt=ms[0]
 bm=None
 try:
  for d in range(2,64):
   v=-T
   a=-T
   bv=None
   for m in od(ms,bm):
    ap(P,bl,m)
    s=-sr(P,not bl,d-1,-T,-a,1)
    ap(P,bl,m)
    if s>v:
     v=s
     bv=m
    if s>a:
     a=s
   bt=bv
   bm=(bv[0][0],bv[0][-1])
 except X:
  pass
 return bt
while (g:=post("/game",{}))["status"]!="done":
 while g["status"]=="your_move":
  P,bl=ps(g["position"])
  m=ch(P,bl)
  s="".join(F[x&7]+str(x//8+1) for x in m[0])
  L=g["legal_moves"]
  s=L[0] if s not in L else s
  g=post("/move",{"game":g["game"],"move":s})
