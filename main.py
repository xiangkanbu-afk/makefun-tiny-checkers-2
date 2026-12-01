import json,os,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL")
MD={};ST={};JP={}
DD={1:((1,1),(1,-1)),3:((-1,1),(-1,-1))}
DD[2]=DD[4]=DD[1]+DD[3]
for v in(1,2,3,4):
 ST[v]=[];JP[v]=[]
 for p in range(32):
  r=p//4;f=(p%4)*2+r%2;sl=[];jl=[]
  for dr,df in DD[v]:
   a,b=r+dr,f+df;c,e=r+2*dr,f+2*df
   if 0<=a<8 and 0<=b<8:sl.append(a*4+b//2)
   if 0<=c<8 and 0<=e<8:jl.append((a*4+b//2,c*4+e//2));MD[p,c*4+e//2]=a*4+b//2
  ST[v].append(sl);JP[v].append(jl)
VP=[0]*160;VM=(0,100,300,-100,-300)
for i in range(32):
 r=i//4;f=(i%4)*2+r%2
 VP[32+i]=100+r*7+(6 if 1<f<6 else 0)+(10 if r==0 else 0)
 VP[96+i]=-(100+(7-r)*7+(6 if 1<f<6 else 0)+(10 if r==7 else 0))
 k=296-abs(7-2*f)-abs(7-2*r);VP[64+i]=k;VP[128+i]=-k
MP={'.':0,'b':1,'B':2,'w':3,'W':4}
G=[0,0,0]
def upd(B,i,nv):
 o=B[i];G[0]+=VP[nv*32+i]-VP[o*32+i];G[1]+=VM[nv]-VM[o];G[2]+=(nv>0)-(o>0);B[i]=nv
def caps(B,p,path,out):
 fd=False;v=B[p]
 for m,l in JP[v][p]:
  w=B[m]
  if w and (w<3)!=(v<3) and not B[l]:
   fd=True;B[m]=0;B[l]=v;B[p]=0
   if v in(1,3) and l//4==(7 if v==1 else 0):out.append(path+(l,))
   else:caps(B,l,path+(l,),out)
   B[p]=v;B[m]=w;B[l]=0
 if not fd and len(path)>1:out.append(path)
def gen(B,s):
 o=[];cp=[]
 for p,v in enumerate(B):
  if v and (v<3)==(s<3):
   for m,l in JP[v][p]:
    if B[m] and (B[m]<3)!=(s<3) and not B[l]:cp.append(p);break
 if cp:
  for p in cp:caps(B,p,(p,),o)
  return o
 st=[]
 for p,v in enumerate(B):
  if v and (v<3)==(s<3):
   for n in ST[v][p]:
    if not B[n]:st.append((p,n))
 return st
def iscap(m):return abs(m[1]//4-m[0]//4)==2
def apply(B,m):
 ch=[(m[0],B[m[0]])];p=m[0];cap=False
 for n in m[1:]:
  if abs(n//4-p//4)==2:
   md=MD[p,n];ch.append((md,B[md]));upd(B,md,0);cap=True
  ch.append((n,B[n]));upd(B,n,B[p]);upd(B,p,0);p=n
 if B[p] in(1,3) and p//4==(7 if B[p]==1 else 0):ch.append((p,B[p]));upd(B,p,B[p]+1)
 return ch,cap
def undo(B,ch):
 for i,v in reversed(ch):upd(B,i,v)
def ev(s):t=G[0]+(G[1]*(14-G[2])//40 if G[2]<14 else 0);return t if s==1 else -t
TT={};ND=[0];BUD=15000
class TO(Exception):pass
def search(B,s,nc,depth,a,b,ply):
 if nc>=40:return 0
 ND[0]+=1
 if ND[0]>BUD:raise TO()
 ms=gen(B,s)
 if not ms:return -100000+ply
 if depth<=0:
  if not iscap(ms[0]):return ev(s)
  depth=1
 key=(bytes(B),s,nc,depth);hit=TT.get(key);hm=None
 if hit and ply>0:
  v,fl,hm=hit
  if fl==0:return v
  if fl==1:a=max(a,v)
  else:b=min(b,v)
  if a>=b:return v
 def sc(m):
  x=10**9 if m==hm else 0
  if iscap(m):
   p=m[0]
   for n in m[1:]:
    if abs(n//4-p//4)==2:x+=500 if B[MD[p,n]] in(2,4) else 200
    p=n
  if (B[m[0]]==1 and m[-1]//4==7) or (B[m[0]]==3 and m[-1]//4==0):x+=150
  return x
 ms.sort(key=sc,reverse=True)
 best=-10**9;bm=ms[0];a0=a
 for m in ms:
  u,cap=apply(B,m)
  v=-search(B,3 if s==1 else 1,0 if cap else nc+1,depth-1,-b,-a,ply+1)
  undo(B,u)
  if v>best:best=v;bm=m
  a=max(a,v)
  if a>=b:break
 TT[key]=(best,0 if a0<best<b else 1 if best>=b else 2,bm)
 return best
def sq(m):return "".join("abcdefgh"[(i%4)*2+(i//4)%2]+str(i//4+1) for i in m)
def choose(pos):
 ps=pos.split();B=[MP[c] for c in ps[0]];s=1 if ps[1]=='b' else 3;nc=int(ps[2])
 G[0]=sum(VP[v*32+i] for i,v in enumerate(B));G[1]=sum(VM[v] for v in B);G[2]=32-B.count(0)
 ms=gen(B,s)
 if len(ms)==1:return sq(ms[0])
 TT.clear();ND[0]=0;best=ms[0]
 try:
  for depth in range(1,30):
   bv=-10**9;bm=best
   for m in sorted(ms,key=lambda m:(m==best,iscap(m)),reverse=True):
    u,cap=apply(B,m)
    v=-search(B,3 if s==1 else 1,0 if cap else nc+1,depth-1,-10**9,-bv if bv>-10**9 else 10**9,1)
    undo(B,u)
    if v>bv:bv=v;bm=m
   best=bm
 except TO:pass
 return sq(best)
def post(p,body):
 req=R.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 return json.load(R.urlopen(req))
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   mv=choose(g["position"])
   if mv not in g["legal_moves"]:mv=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":mv})
