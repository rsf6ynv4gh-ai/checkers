import json,os,sys,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
def post(p,b):
 r=U.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with U.urlopen(r) as x:return json.load(x)
XY=[(i%4*2+i//4%2,i//4)for i in range(32)]
SQ=["abcdefgh"[x]+str(y+1)for x,y in XY]
L=[1,2,3,4,4,3,2,1];C=[0,0,3,6,6,3,0,0]
VM=[100+y*5+18*(y==6)+C[x]+7*(y==0)for x,y in XY]
VK=[L[x]+L[y]for x,y in XY]
def ix(x,y):return y*4+x//2 if 0<=x<8 and 0<=y<8 and(x+y)%2==0 else-1
NB=[]
for x,y in XY:
 d=[]
 for dx,dy in((-1,1),(1,1),(-1,-1),(1,-1)):
  j=ix(x+dx,y+dy);k=ix(x+2*dx,y+2*dy)
  if j>=0:d.append((j,k,dy))
 NB.append(d)
def rc(bd,pos,path,taken,s,caps):
 p=bd[pos];kg=abs(p)==2;ext=0
 for j,k,dy in NB[pos]:
  if not kg and dy!=s:continue
  if k>=0 and bd[j]*s<0 and bd[k]==0:
   ext=1;nb=bd[:];nb[pos]=0;nb[j]=0
   cr=abs(p)==1 and XY[k][1]==(7 if s>0 else 0);nb[k]=2*s if cr else p
   if cr:caps.append((path+(k,),taken+(j,),1))
   else:rc(nb,k,path+(k,),taken+(j,),s,caps)
 if not ext and taken:caps.append((path,taken,0))
def gen(b,s):
 caps=[];steps=[]
 for i,p in enumerate(b):
  if p*s<=0:continue
  kg=abs(p)==2;cap=0
  for j,k,dy in NB[i]:
   if not kg and dy!=s:continue
   if b[j]==0:steps.append(((i,j),(),0))
   elif k>=0 and b[j]*s<0 and b[k]==0:cap=1
  if cap:rc(b,i,(i,),(),s,caps)
 return caps or steps
def app(b,m,s):
 nb=b[:];p=nb[m[0][0]];nb[m[0][0]]=0
 for t in m[1]:nb[t]=0
 nb[m[0][-1]]=2*s if m[2]else p
 return nb
def ev(b,s):
 sc=0;md=0;tot=sum(1 for p in b if p);km=3 if tot<=8 else 1
 for i,p in enumerate(b):
  if not p:continue
  if p==1:sc+=VM[i];md+=100
  elif p==-1:sc-=VM[31-i];md-=100
  elif p==2:sc+=300+VK[i]*km;md+=300
  else:sc-=300+VK[i]*km;md-=300
 if tot<16:sc+=md*(16-tot)//16
 return sc*s
class Stop(Exception):pass
N=0;TT={}
def tick():
 global N;N+=1
 if N>BD:raise Stop
def od(ms,b,tm=None):
 return sorted(ms,key=lambda m:(m==tm,sum(abs(b[t])for t in m[1]),m[2]),reverse=True)
def q(b,s,a,be,ply,nc,ms=None):
 tick()
 if nc>=40:return 0
 ms=gen(b,s)if ms is None else ms
 if not ms:return-100000+ply
 if ply>=400:return 0
 if not ms[0][1]:return ev(b,s)
 best=-1000000
 for m in od(ms,b):
  v=-q(app(b,m,s),-s,-be,-a,ply+1,0)
  if v>best:best=v
  if v>a:a=v
  if a>=be:break
 return best
def sr(b,s,d,a,be,ply,nc):
 tick()
 if nc>=40:return 0
 ms=gen(b,s)
 if not ms:return-100000+ply
 if ply>=400:return 0
 if d<=0:return q(b,s,a,be,ply,nc,ms)
 key=(tuple(b),s,nc)if d>2 else None;hit=TT.get(key)if key else None;tm=None
 if hit and hit[0]>=d:
  _,val,fl,tm=hit
  if fl==0:return val
  if fl==1:a=max(a,val)
  else:be=min(be,val)
  if a>=be:return val
 a0=a;best=-1000000;bm=ms[0]
 for i,m in enumerate(od(ms,b,tm)):
  rd=d-2 if i>2 and d>2 and not m[1]else d-1
  v=-sr(app(b,m,s),-s,rd,-be,-a,ply+1,0 if m[1]else nc+1)
  if rd<d-1 and v>a:v=-sr(app(b,m,s),-s,d-1,-be,-a,ply+1,nc+1)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:break
 if key:TT[key]=(d,best,(best>=be)+(best<=a0)*2,bm)
 return best
def name(m):return"".join(SQ[i]for i in m[0])
def fb(legal):
 def r(mv):
  p=[mv[i:i+2]for i in range(0,len(mv),2)];j=(len(p)-1)*(abs(int(p[1][1])-int(p[0][1]))==2)
  return(j,p[-1][1]in"18")
 return max(legal,key=r)
def choose(pos,legal,plies):
 global N,BD,TT
 f=pos.split();mp={".":0,"b":1,"B":2,"w":-1,"W":-2};b=[mp[c]for c in f[0]]
 s=1 if f[1]=="b"else-1;nc=int(f[2])if len(f)>2 else 0
 ls=set(legal);ms=[m for m in gen(b,s)if name(m)in ls]
 if not ms:return fb(legal)
 if len(ms)==1:return name(ms[0])
 tot=sum(1 for p in b if p);BD=20000 if tot<=10 else 8500 if tot<=16 else 6000
 N=0;TT={};best=ms[0]
 for d in range(1,17):
  try:
   a=-1000000;bm=best
   cand=[best]+[m for m in od(ms,b)if m!=best]
   for m in cand:
    v=-sr(app(b,m,s),-s,d-1,-1000000,-a,plies+1,0 if m[1]else nc+1)
    if v>a:a=v;bm=m
   best=bm
   if a>90000:break
  except Stop:break
 return name(best)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"],g.get("plies",0))})
