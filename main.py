import json,os,sys,urllib.request
# board: bytes of 32 squares, 0 empty 1/2 black man/king 3/4 white man/king
SQ=[(i//4,(i%4)*2+(i//4&1)) for i in range(32)]
NM=[chr(97+c)+str(r+1) for r,c in SQ]
D=[(1,-1),(1,1),(-1,-1),(-1,1)]
STP=[[] for _ in range(32)];JMP=[[] for _ in range(32)]
for i,(r,c) in enumerate(SQ):
 for d,(dr,dc) in enumerate(D):
  r1,c1=r+dr,c+dc
  if 0<=r1<8 and 0<=c1<8:
   j=r1*4+c1//2;STP[i].append((d,j))
   r2,c2=r+2*dr,c+2*dc
   if 0<=r2<8 and 0<=c2<8:JMP[i].append((d,j,r2*4+c2//2))
def dirs(p):
 return (0,1) if p==1 else (2,3) if p==3 else (0,1,2,3)
def caps(b,i,p,bl,path,out):
 ex=False
 for d,mid,land in JMP[i]:
  if d not in dirs(p):continue
  mp=b[mid]
  if mp and (mp<3)!=bl and not b[land]:
   ex=True;np=p;end=land//4 in (0,7) and p in (1,3)
   if end:np=p+1
   b[i]=0;b[mid]=0;b[land]=np;path.append(land)
   if end:out.append(tuple(path))
   else:caps(b,land,np,bl,path,out)
   path.pop();b[i]=p;b[mid]=mp;b[land]=0
 if not ex and len(path)>1:out.append(tuple(path))
def moves(b,bl):
 out=[]
 for i in range(32):
  p=b[i]
  if p and (p<3)==bl:caps(bytearray(b),i,p,bl,[i],out)
 if out:return out
 for i in range(32):
  p=b[i]
  if p and (p<3)==bl:
   for d,j in STP[i]:
    if d in dirs(p) and not b[j]:
     out.append((i,j))
 return out
def apply(b,mv):
 b=bytearray(b);p=b[mv[0]];cap=False
 for a,z in zip(mv,mv[1:]):
  if abs(z//4-a//4)==2:
   r1,c1=SQ[a];r2,c2=SQ[z];mr,mc=(r1+r2)//2,(c1+c2)//2;mi=mr*4+mc//2
   b[mi]=0;cap=True
  b[z]=p;b[a]=0;a=z
 if p in (1,3) and mv[-1]//4 in (0,7):b[mv[-1]]=p+1
 return bytes(b),cap
def ev(b):
 s=0
 for i,p in enumerate(b):
  if not p:continue
  r,c=SQ[i];cen=3-abs(2*c-7)//2
  if p==1:v=100+r*8+cen*2+(6 if r==0 else 0)
  elif p==3:v=-(100+(7-r)*8+cen*2+(6 if r==7 else 0))
  elif p==2:v=295+cen*3
  else:v=-(295+cen*3)
  s+=v
 return s
TT={};ND=[0];BUD=[16000]
class TO(Exception):pass
def search(b,bl,dep,a,be,ncp,ply):
 ND[0]+=1
 if ND[0]>BUD[0]:raise TO()
 if ncp>=40:return 0
 key=(b,bl,dep)
 t=TT.get(key)
 if t and t[0]>=dep:return t[1]
 ms=moves(b,bl)
 tm=t[2] if t else None
 if not ms:return -10000+ply
 if dep<=0:
  if any(abs(m[1]//4-m[0]//4)==2 for m in ms):dep=1
  else:
   v=ev(b);return v if bl else -v
 ms.sort(key=lambda m:(-(len(m)), m[-1]//4 in (0,7)),reverse=False)
 # order: longer captures first, crowning first (stable deterministic)
 ms.sort(key=lambda m:-(len(m)*10+(5 if m[-1]//4 in (0,7) else 0)))
 best=-10**9;bm=None
 if tm in ms:ms.remove(tm);ms.insert(0,tm)
 for m in ms:
  nb,cap=apply(b,m)
  v=-search(nb,not bl,dep-1,-be,-a,0 if cap else ncp+1,ply+1)
  if v>best:best=v;bm=m
  if best>a:a=best
  if a>=be:break
 TT[key]=(dep,best,bm)
 return best
def choose(pos,legal):
 f=pos.split();b=bytes(1 if x=='b' else 2 if x=='B' else 3 if x=='w' else 4 if x=='W' else 0 for x in f[0]);bl=f[1]=='b';ncp=int(f[2])
 ms=moves(b,bl)
 by={}
 for m in ms:by[''.join(NM[i] for i in m)]=m
 cand=[x for x in legal if x in by]
 if not cand:return legal[0]
 if len(cand)==1:return cand[0]
 ND[0]=0;best=cand[0];bv=-10**9
 npieces=sum(1 for x in b if x);BUD[0]=45000 if npieces<=10 else 26000 if npieces<=14 else 16000
 dep=1
 try:
  while dep<=16:
   cb=best;cv=-10**9;a=-10**9
   for name in cand:
    nb,cap=apply(b,by[name])
    v=-search(nb,not bl,dep-1,-10**9,-a,0 if cap else ncp+1,1)
    if v>cv:cv=v;cb=name
    if v>a:a=v
   best,bv=cb,cv;dep+=1
 except TO:
  pass
 return best
def main():
 U=os.environ["MAKEFUN_ENV_URL"]
 def post(p,body):
  q=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
  with urllib.request.urlopen(q) as r:return json.load(r)
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
if __name__=="__main__" and os.environ.get("MAKEFUN_ENV_URL"):main()
