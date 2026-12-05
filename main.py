import os,json,urllib.request as U
ST=[-1]*128;JP=[-1]*128
for s in range(32):
 r,f=s>>2,((s&3)<<1|(s>>2&1))
 for d in range(4):
  dr,df=1-(d//2)*2,d%2*2-1;r1,f1=r+dr,f+df
  if 0<=r1<8 and 0<=f1<8:
   ST[s*4+d]=r1*4+(f1>>1);r2,f2=r1+dr,f1+df
   if 0<=r2<8 and 0<=f2<8:JP[s*4+d]=r2*4+(f2>>1)
MP=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
KP=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
CR=[15<<28,15];TT={};ND=[0];BUD=[16000];AB=[0]
def bits(m):
 while m:l=m&-m;yield l.bit_length()-1;m^=l
def jumps(s0,s,kg,lo,hi,occ,them,tk,out):
 ay=0
 for d in range(lo,hi+1):
  land=JP[s*4+d]
  if land<0 or occ>>land&1:continue
  mid=ST[s*4+d]
  if not them>>mid&1:continue
  ay=1;t=tk|(1<<mid)
  if not kg and CR[lo>0]>>land&1:out.append(s0|land<<5|t<<10|1<<42)
  else:jumps(s0,land,kg,lo,hi,occ&~(1<<mid),them&~(1<<mid),t,out)
 if not ay and tk:out.append(s0|s<<5|tk<<10)
def gen(B,W,K,side):
 us,them=(B,W) if side==0 else (W,B);occ=us|them;lo=0 if side==0 else 2;out=[]
 for s in bits(us):
  kg=K>>s&1;a,b=(0,3) if kg else (lo,lo+1);jumps(s,s,kg,a,b,occ&~(1<<s),them,0,out)
 if out:return out
 for s in bits(us):
  kg=K>>s&1;a,b=(0,3) if kg else (lo,lo+1)
  for d in range(a,b+1):
   t=ST[s*4+d]
   if t>=0 and not occ>>t&1:out.append(s|t<<5|(1<<42 if not kg and CR[side]>>t&1 else 0))
 return out
def apply(B,W,K,side,m):
 fr=m&31;to=(m>>5)&31;caps=(m>>10)&0xFFFFFFFF;us,them=(B,W) if side==0 else (W,B);wk=K>>fr&1
 us=us^(1<<fr)|(1<<to);them&=~caps;K&=~caps
 if wk:K=K&~(1<<fr)|(1<<to)
 elif (m>>42)&1:K|=1<<to
 return (us,them,K) if side==0 else (them,us,K)
def ev(B,W,K,side):
 mat=pos=pc=0
 for m,sg in((B,1),(W,-1)):
  while m:
   l=m&-m;s=l.bit_length()-1;m^=l;pc+=1
   if K>>s&1:mat+=130*sg;pos+=KP[s]*sg
   else:mat+=100*sg;pos+=MP[s if sg>0 else 31-s]*sg
 sc=mat+pos+int(mat*(24-pc)/96)
 return sc if side==0 else -sc
def neg(B,W,K,side,quiet,depth,alpha,beta):
 ND[0]+=1
 if ND[0]>BUD[0]:AB[0]=1;return 0
 if quiet>=40:return 0
 mv=gen(B,W,K,side)
 if not mv:return -100000
 if depth<=0 and not (mv[0]>>10&0xFFFFFFFF):return ev(B,W,K,side)
 tt=TT.get((B,W,K,side));tm=tt[3] if tt else -1
 if tt and tt[0]>=depth and (tt[1]==0 or tt[1]==1 and tt[2]>=beta or tt[1]==2 and tt[2]<=alpha):return tt[2]
 mv.sort(key=lambda m:10**12 if m==tm else 10**10+c.bit_count()*4 if (c:=(m>>10)&0xFFFFFFFF) else 0,reverse=True)
 a0=alpha;best=-10**9;bm=mv[0]
 for m in mv:
  nB,nW,nK=apply(B,W,K,side,m);nq=0 if (m>>10)&0xFFFFFFFF else quiet+1
  sc=-neg(nB,nW,nK,side^1,nq,depth-1,-beta,-alpha)
  if AB[0]:return 0
  if sc>best:best,bm=sc,m
  if sc>alpha:
   alpha=sc
   if alpha>=beta:break
 TT[(B,W,K,side)]=(depth,0 if a0<best<beta else 1 if best>=beta else 2,best,bm)
 return best
SQ={}
for i in range(32):SQ["abcdefgh"[((i&3)<<1|(i>>2&1))]+str(i//4+1)]=i
def choose(pos,legal):
 p=pos.split();B=W=K=0
 for i,ch in enumerate(p[0]):
  B|=1<<i if ch in"bB" else 0;W|=1<<i if ch in"wW" else 0;K|=1<<i if ch in"BW" else 0
 side=0 if p[1]=="b" else 1;quiet=int(p[2]);mv=gen(B,W,K,side);want={}
 for s in legal:
  q=[SQ[s[i:i+2]] for i in range(0,len(s),2)];caps=0;prev=q[0]
  for t in q[1:]:
   if abs((t>>2)-(prev>>2))==2:caps|=1<<ST[prev*4+[JP[prev*4+d] for d in range(4)].index(t)]
   prev=t
  want[(q[0],q[-1],caps)]=s
 np_=(B|W).bit_count();BUD[0]=[40000,26000,16000][(np_>10)+(np_>14)]
 TT.clear();best=mv[0];depth=1
 while depth<14:
  AB[0]=0;ND[0]=0;alpha=-10**9;bb=best;bs=-10**9
  for m in mv:
   nB,nW,nK=apply(B,W,K,side,m)
   sc=-neg(nB,nW,nK,side^1,0 if (m>>10)&0xFFFFFFFF else quiet+1,depth-1,-10**9,-alpha)
   if AB[0]:break
   if sc>bs:bs,bb=sc,m
   if sc>alpha:alpha=sc
  if AB[0]:break
  best=bb;depth+=1
 return want.get((best&31,(best>>5)&31,(best>>10)&0xFFFFFFFF),legal[0])
def post(p,o=None):
 return json.loads(U.urlopen(U.Request(BASE+p,data=json.dumps(o or {}).encode(),headers={"Content-Type":"application/json"})).read())
BASE=os.getenv("MAKEFUN_ENV_URL","")
while 1:
 g=post("/game")
 if g.get("status")=="done":break
 post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
