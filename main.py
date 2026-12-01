import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=u.Request(E+p,json.dumps(b).encode(),{"content-type":"application/json"})
 with u.urlopen(r)as x:return json.load(x)
C=[(i//4,(i%4)*2+(i//4)%2)for i in range(32)]
def sq(r,f):return r*4+f//2 if-1<r<8 and-1<f<8 and(r+f)%2==0 else-1
D=((-1,-1),(-1,1),(1,-1),(1,1));NB=[[sq(r+a,f+b)for a,b in D]for r,f in C];JP=[[(sq(r+a,f+b),sq(r+2*a,f+2*b))for a,b in D]for r,f in C]
def own(p,s):return p in("b","B")if s=="b"else p in("w","W")
def op(s):return"w"if s=="b"else"b"
def ds(p):return(2,3)if p=="b"else(0,1)if p=="w"else(0,1,2,3)
def gen(b,s):
 caps=[];steps=[]
 for i,p in enumerate(b):
  if not own(p,s):continue
  def dfs(pos,path):
   fnd=0
   for d in ds(p):
    m,l=JP[pos][d]
    if m>=0 and l>=0 and own(b[m],op(s))and b[l]==".":
     fnd=1;old=b[m];b[pos]=b[m]=".";cr=p in("b","w")and C[l][0]in(0,7);b[l]=p.upper()if cr else p
     caps.append(path+[l])if cr else dfs(l,path+[l])
     b[pos]=p;b[m]=old;b[l]="."
   if not fnd and len(path)>1:caps.append(path)
  dfs(i,[i])
  for d in ds(p):
   n=NB[i][d]
   if n>=0 and b[n]==".":steps.append([i,n])
 return caps or steps
def apply(b,path):
 nb=b[:];p=nb[path[0]];nb[path[0]]=".";cap=0
 for a,c in zip(path,path[1:]):
  if abs(C[a][0]-C[c][0])==2:cap=1;nb[sq((C[a][0]+C[c][0])//2,(C[a][1]+C[c][1])//2)]="."
 nb[path[-1]]=p.upper()if p in("b","w")and C[path[-1]][0]in(0,7)else p
 return nb,cap
def ev(b,s,nc):
 sc=md=pc=0
 for i,p in enumerate(b):
  if p==".":continue
  pc+=1;r,f=C[i];base=290 if p.isupper()else 100
  if p.isupper():v=base+((f if f<4 else 7-f)+(r if r<4 else 7-r))*3
  else:
   adv=r if p=="b"else 7-r;v=base+adv*6+(3 if 2<=f<=5 else 0)+(7 if adv==0 else 0)
  v+=sum(NB[i][d]>=0 and b[NB[i][d]]=="."for d in ds(p))*2
  if own(p,s):sc+=v;md+=base
  else:sc-=v;md-=base
 sc+=md//10+(md//12 if pc<=8 else 0)
 return sc-nc*(2 if md>0 else-1 if md<0 else 0)
N=0;BUD=12000;TT={}
def order(b,moves,ttm=None):
 def key(m):
  v=100000 if m==ttm else 0
  for a,c in zip(m,m[1:]):
   if abs(C[a][0]-C[c][0])==2:v+=320 if b[sq((C[a][0]+C[c][0])//2,(C[a][1]+C[c][1])//2)].isupper()else 110
  p=b[m[0]];v+=90*(p in("b","w")and C[m[-1]][0]in(0,7))
  return-v
 return sorted(moves,key=key)
def qs(b,s,nc,a,be,ply):
 global N;N+=1
 if N>BUD:raise RuntimeError
 if nc>=40:return 0
 moves=gen(b,s)
 if not moves:return-100000+ply
 if abs(C[moves[0][0]][0]-C[moves[0][1]][0])!=2:return ev(b,s,nc)
 best=-10**9
 for m in order(b,moves):
  nb,_=apply(b,m);v=-qs(nb,op(s),0,-be,-a,ply+1);best=max(best,v);a=max(a,v)
  if a>=be:break
 return best
def search(b,s,nc,depth,a,be,ply):
 global N;N+=1
 if N>BUD:raise RuntimeError
 if nc>=40:return 0
 moves=gen(b,s)
 if not moves:return-100000+ply
 if depth==0:return qs(b,s,nc,a,be,ply)
 key="".join(b)+s+chr(nc);tt=TT.get(key);ttm=None
 if tt:
  td,tv,tf,ttm=tt
  if td>=depth:
   if tf==0:return tv
   if tf==1:a=max(a,tv)
   else:be=min(be,tv)
   if a>=be:return tv
 a0=a;best=-10**9;bm=None
 for m in order(b,moves,ttm):
  nb,cap=apply(b,m);v=-search(nb,op(s),0 if cap else nc+1,depth-1,-be,-a,ply+1)
  if v>best:best=v;bm=m
  a=max(a,v)
  if a>=be:break
 TT[key]=(depth,best,(best>=be)+2*(best<=a0),bm)
 return best
def choose(position,legal):
 global N,BUD,TT
 if len(legal)==1:return legal[0]
 t=position.split();b=list(t[0]);s=t[1];nc=int(t[2])if len(t)>2 else 0;pc=32-b.count(".")
 BUD=(42000,28000,18000,12000)[(pc>=8)+(pc>=12)+(pc>=18)];TT={};N=0
 roots=order(b,[[sq(int(m[i+1])-1,ord(m[i])-97)for i in range(0,len(m),2)]for m in legal]);best=roots[0]
 for depth in range(1,15):
  try:
   a=-10**9;cur=best;bv=-10**9
   for m in roots:
    nb,cap=apply(b,m);v=-search(nb,op(s),0 if cap else nc+1,depth-1,-10**9,-a,1)
    if v>bv:bv=v;cur=m
    a=max(a,v)
   best=cur;roots=[best]+[m for m in roots if m!=best]
  except RuntimeError:break
 return"".join(chr(97+C[i][1])+str(C[i][0]+1)for i in best)
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
