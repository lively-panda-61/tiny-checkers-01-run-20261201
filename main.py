import json,os,sys
from urllib import request as Q
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
S=[-1]*128;J=[-1]*128;D=((1,-1),(1,1),(-1,-1),(-1,1));DG=((0,2),(2,4),(0,4))
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 for d,(dr,df) in enumerate(D):
  r1=r+dr;f1=f+df
  if 0<=r1<8 and 0<=f1<8:S[q*4+d]=r1*4+(f1>>1)
  r2=r1+dr;f2=f1+df
  if 0<=r2<8 and 0<=f2<8:J[q*4+d]=r2*4+(f2>>1)
ADV=(0,0,2,4,7,11,16,0);BR=(0,0,8,0,4,0,8,0)
TT={};N=0;LIM=6000
class Ab(Exception):pass
def parse(p):
 B=W=K=0
 for i,c in enumerate(p[:32]):
  j="bBwW".find(c)
  if j<0:continue
  if j<2:B|=1<<i
  else:W|=1<<i
  if j%2:K|=1<<i
 return B,W,K,0 if p[33]=='b' else 1
def jumps(side,cur,king,path,caps,oc,th,out):
 any=False
 for d in range(*DG[2 if king else side]):
  land=J[cur*4+d]
  if land<0 or oc>>land&1:continue
  mid=S[cur*4+d]
  if not th>>mid&1:continue
  any=True;t=caps|1<<mid
  if not king and (land>=28 if side==0 else land<4):out.append((path+(land,),t,True))
  else:jumps(side,land,king,path+(land,),t,oc&~(1<<mid),th&~(1<<mid),out)
 if not any:out.append((path,caps,False))
def gen(B,W,K,side):
 us,th=(B,W) if side==0 else (W,B);oc=B|W;out=[];m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;king=K>>s&1;o2=oc&~b
  for d in range(*DG[2 if king else side]):
   land=J[s*4+d]
   if land<0 or o2>>land&1:continue
   mid=S[s*4+d]
   if not th>>mid&1:continue
   t=1<<mid
   if not king and (land>=28 if side==0 else land<4):out.append(((s,land),t,True))
   else:jumps(side,land,king,(s,land),t,o2&~t,th&~t,out)
 if out:return out
 m=us
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;king=K>>s&1
  for d in range(*DG[2 if king else side]):
   t=S[s*4+d]
   if t>=0 and not oc>>t&1:out.append(((s,t),0,(t>=28 if side==0 else t<4) and not king))
 return out
def apply(B,W,K,side,mv):
 path,caps,crown=mv;s=path[0];t=path[-1];kg=K>>s&1
 if side==0:B,W=B&~(1<<s)|1<<t,W&~caps
 else:W,B=W&~(1<<s)|1<<t,B&~caps
 K=K&~caps&~(1<<s)
 if kg or crown:K|=1<<t
 return B,W,K
def ev(B,W,K,side):
 mat=pos=0
 for m,sg in((B,1),(W,-1)):
  while m:
   b=m&-m;s=b.bit_length()-1;m^=b;q=31-s if sg<0 else s;r=q>>2;f=(q&3)*2+(r&1)
   if K>>s&1:mat+=130*sg;pos+=sg*(3*(min(f,7-f)+min(r,7-r))-6)
   else:
    mat+=100*sg;v=ADV[r]
    if 2<=r<=5 and 2<=f<=5:v+=3
    if f==0 or f==7:v-=1
    if r==0:v+=BR[f]
    pos+=sg*v
 pc=(B|W).bit_count();sc=mat+pos+int(mat*(24-pc)/96)
 return sc if side==0 else -sc
def srch(B,W,K,side,dep,al,be,ply):
 global N;N+=1
 if N>LIM:raise Ab
 key=(B,W,K,side);e=TT.get(key);bm=None
 if e and e[0]>=dep:
  bm=e[3]
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>al:al=e[1]
  if e[2]==2 and e[1]<be:be=e[1]
  if al>=be:return e[1]
 ms=gen(B,W,K,side)
 if not ms:return ply-100000
 oa=al
 if dep<=0:
  v=ev(B,W,K,side)
  if v>=be:return v
  if v>al:al=v
  ms=[m for m in ms if m[1]]
  if not ms:return v
 else:v=-100000
 ms.sort(key=lambda m:(m!=bm,-m[1].bit_count(),-m[2]))
 for m in ms:
  s=-srch(*apply(B,W,K,side,m),1-side,dep-1,-be,-al,ply+1)
  if s>v:v=s;bm=m
  if v>al:al=v
  if al>=be:break
 if len(TT)>300000:TT.clear()
 TT[key]=(dep,v,(v<=oa)*2+(v>=be),bm)
 return v
def root(B,W,K,side):
 global LIM,N
 ms=gen(B,W,K,side)
 if len(ms)==1:return ms[0]
 pc=(B|W).bit_count()
 LIM=20000 if pc<=12 else 9000 if pc<=18 else 6000
 best=ms[0]
 ms.sort(key=lambda m:(-m[1].bit_count(),-m[2],m[0]))
 for d in range(1,13):
  N=0
  try:
   al=-100000;bm=ms[0]
   for m in ms:
    s=-srch(*apply(B,W,K,side,m),1-side,d-1,-100000,-al,1)
    if s>al:al=s;bm=m
   best=bm;ms.remove(bm);ms.insert(0,bm)
  except Ab:break
 return best
def post(p,b):
 q=Q.Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"})
 try:
  with Q.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(f"{p}: {e}")
def mstr(p):
 return "".join(chr(97+(s&3)*2+((s>>2)&1))+str((s>>2)+1) for s in p)
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   B,W,K,side=parse(g["position"])
   g=post("/move",{"game":g["game"],"move":mstr(root(B,W,K,side)[0])})
  print(g,file=sys.stderr)
 print("done",g,file=sys.stderr)
