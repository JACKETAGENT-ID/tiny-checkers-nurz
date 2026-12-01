import json,os,sys,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 q=u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with u.urlopen(q) as r:return json.load(r)
F="abcdefgh"
def P(s):
 a=b=c=d=0
 for i,ch in enumerate(s.split()[0]):
  r=i//4;f=(i%4)*2+(r&1);x=1<<(r*8+f)
  if ch=="b":a|=x
  elif ch=="B":b|=x
  elif ch=="w":c|=x
  elif ch=="W":d|=x
 return a,b,c,d
def G(a,b,c,d,s):
 mn,kg=(a,b) if s==0 else (c,d)
 fo=(c|d) if s==0 else (a|b)
 oc=a|b|c|d
 R=[]
 def J(f,r,fo,oc,pth,cp,kg_):
  z=[]
  for df,dr in((1,1),(-1,1),(1,-1),(-1,-1)):
   if kg_ or (s==0 and dr==1) or (s==1 and dr==-1):
    mf,nr,lf,lr=f+df,r+dr,f+2*df,r+2*dr
    if 0<=lf<8 and 0<=lr<8:
     m=1<<(nr*8+mf)
     if fo&m:
      l=1<<(lr*8+lf)
      if not oc&l:
       q=pth+(lr*8+lf,)
       if (not kg_) and ((s==0 and lr==7) or (s==1 and lr==0)):z.append((q,cp|m,1))
       else:
        w=J(lf,lr,fo^m,oc^m^(1<<(r*8+f))^l,q,cp|m,kg_);z+=w if w else[(q,cp|m,0)]
  return z
 for src,kg_ in((mn,0),(kg,1)):
  p=src
  while p:
   q=p&-p;p^=q;i=q.bit_length()-1
   for q2,cp,cr in J(i&7,i>>3,fo,oc,(i,),0,kg_):R.append((i,q2[-1],cp,cr,q2))
 if R:return R
 for src,kg_ in((mn,0),(kg,1)):
  p=src
  while p:
   q=p&-p;p^=q;i=q.bit_length()-1;f,r=i&7,i>>3
   for df,dr in((1,1),(-1,1),(1,-1),(-1,-1)):
    if kg_ or (s==0 and dr==1) or (s==1 and dr==-1):
     nf,nr=f+df,r+dr
     if 0<=nf<8 and 0<=nr<8:
      t=1<<(nr*8+nf)
      if not oc&t:R.append((i,nr*8+nf,0,1 if (not kg_) and ((s==0 and nr==7) or (s==1 and nr==0)) else 0,(i,nr*8+nf)))
 return R
def E(a,b,c,d,s):
 v=0
 p=a
 while p:
  q=p&-p;p^=q;i=q.bit_length()-1;v+=100+3*(i>>3)+(2 if 1<(i&7)<6 else 0)
 p=b
 while p:
  q=p&-p;p^=q;i=q.bit_length()-1;v+=200+(2 if 1<(i&7)<6 else 0)
 p=c
 while p:
  q=p&-p;p^=q;i=q.bit_length()-1;v-=100+3*(7-(i>>3))+(2 if 1<(i&7)<6 else 0)
 p=d
 while p:
  q=p&-p;p^=q;i=q.bit_length()-1;v-=200+(2 if 1<(i&7)<6 else 0)
 return v if s==0 else -v
def A(a,b,c,d,s,m):
 f,t,cp,cr,pth=m
 mn,kg=(a,b) if s==0 else (c,d)
 if (kg>>f)&1:nkg=kg^(1<<f)|(1<<t);nmn=mn
 elif cr:nmn=mn^(1<<f);nkg=kg|(1<<t)
 else:nmn=mn^(1<<f)|(1<<t);nkg=kg
 return (nmn,nkg,c&~cp,d&~cp) if s==0 else (a&~cp,b&~cp,nmn,nkg)
BUD=20000
N=0
TT={}
class X(Exception):pass
def S(a,b,c,d,s,dep,al,be):
 global N;N+=1
 if N>BUD:raise X
 mv=G(a,b,c,d,s)
 if not mv:return-10000-dep
 if dep<=0:
  cp=[m for m in mv if m[2]]
  if not cp:return E(a,b,c,d,s)+4
  mv=cp
 k=a|(b<<64)|(c<<128)|(d<<192)|(s<<256)
 t=TT.get(k)
 if t and t[0]>=dep:
  if t[2]==0:return t[1]
  if t[2]==1 and t[1]>al:al=t[1]
  if t[2]==2 and t[1]<be:be=t[1]
  if al>=be:return t[1]
 mv.sort(key=lambda m:(m[2].bit_count(),m[3]),reverse=True)
 if t and t[3] in mv:mv.remove(t[3]);mv.insert(0,t[3])
 bv=-10**9;bm=None;a0=al
 for f,t2,cp,cr,pth in mv:
  na,nb,nc,nd=A(a,b,c,d,s,(f,t2,cp,cr,pth))
  v=-S(na,nb,nc,nd,1-s,dep-1,-be,-al)
  if v>bv:bv=v;bm=(f,t2,cp,cr,pth)
  if v>al:al=v
  if al>=be:break
 TT[k]=(dep,bv,0 if a0<bv<be else 1 if bv>=be else 2,bm)
 return bv
def R_(a,b,c,d,s,mv):
 global N,BUD;N=0;BUD=6000+500*(24-(a|b|c|d).bit_count())
 if len(TT)>250000:TT.clear()
 best=mv[0];dep=1
 while dep<40:
  try:
   bv=-10**9;al=-10**9;b2=mv[0]
   for m in mv:
    na,nb,nc,nd=A(a,b,c,d,s,m)
    v=-S(na,nb,nc,nd,1-s,dep-1,-10**9,-al)
    if v>bv:bv=v;b2=m
    if v>al:al=v
   best=b2;dep+=1
  except X:break
 return best
while 1:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  ps=g["position"].split()
  a,b,c,d=P(g["position"]);s=0 if ps[1]=="b" else 1
  mv=G(a,b,c,d,s)
  ms=["".join(F[p&7]+str((p>>3)+1) for p in m[4]) for m in mv]
  if set(ms)!=set(g["legal_moves"]):
   g=post("/move",{"game":g["game"],"move":max(g["legal_moves"],key=len)});continue
  m=R_(a,b,c,d,s,mv) if len(mv)>1 else mv[0]
  g=post("/move",{"game":g["game"],"move":"".join(F[p&7]+str((p>>3)+1) for p in m[4])})
 print("game",g["game"],g.get("outcome"),g.get("reason"),file=sys.stderr)
