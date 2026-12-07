import os,json,sys,urllib.request
S=[chr(97+2*(i%4)+i//4%2)+str(i//4+1) for i in range(32)]
T=[]
for s in range(3):
 a=[]
 for i in range(32):
  x=2*(i%4)+i//4%2;y=i//4;r=[]
  for dy in ((1,) if s==0 else (-1,) if s==1 else (1,-1)):
   for dx in (-1,1):
    u=x+dx;v=y+dy
    if 0<=u<8 and 0<=v<8:
     j=v*4+u//2;u+=dx;v+=dy
     r.append((j,v*4+u//2 if 0<=u<8 and 0<=v<8 else -1))
  a.append(r)
 T.append(a)
J=[]
for s in range(2):
 a={}
 for i in range(32):
  for j,q in T[s][i]:
   if q>=0:a[j-i,q-i]=a.get((j-i,q-i),0)|1<<i
 J.append([(u,v,m) for (u,v),m in a.items()])
V=[[[175+14-abs(7-2*(2*(i%4)+i//4%2))-abs(7-2*(i//4)) if k else 100+1*(i//4 if s==0 else 7-i//4)+9*(i//4==(0 if s==0 else 7)) for i in range(32)] for k in range(2)] for s in range(2)]
def parse(p,plies=0):
 b,s,h=p.split();s=int(s=='w');p=o=k=0
 for i,c in enumerate(b):
  if c!='.':
   if (c.lower()=='w')==bool(s):p|=1<<i
   else:o|=1<<i
   if c.isupper():k|=1<<i
 return p,o,k,s,int(h),400-plies
def gen(z,leaf=0):
 p,o,k,s,h,t=z;out=[];mask=0;empty=4294967295^(p|o)
 for side in range(2):
  u=p if side==s else p&k
  if u:
   for a,b,c in J[side]:mask|=u&c&(o>>a if a>0 else o<<-a)&(empty>>b if b>0 else empty<<-b)
 bits=mask or p
 def jump(i,b,e,path):
  found=False
  for j,q in T[2 if king else s][i]:
   if q>=0 and e>>j&1 and not (b|e)>>q&1:
    found=True;f=1<<q;ee=e^(1<<j);pp=path+(q,)
    if not king and q//4==(7 if s==0 else 0):
     out.append((pp,(ee,b|f,(k&(b|ee))|f,1-s,0,t-1),len(pp)-1))
    else:jump(q,b,ee,pp)
  if not found and len(path)>1:
   f=1<<i;kk=(k&(b|e))|(f if king else 0)
   out.append((path,(e,b|f,kk,1-s,0,t-1),len(path)-1))
 while bits:
  f=bits&-bits;bits-=f;i=f.bit_length()-1;king=bool(k&f);b=p^f
  if mask:jump(i,b,o,(i,))
  else:
   for j,q in T[2 if king else s][i]:
    a=1<<j
    if not (p|o)&a:
     kk=k&~f
     if king or j//4==(7 if s==0 else 0):kk|=a
     out.append(((i,j),(o,b|a,kk,1-s,h+1,t-1),0))
     if leaf:return out
 return out
def evaluate(z):
 p,o,k,s,h,t=z;e=m=0
 for b,c in ((p,1),(o,-1)):
  while b:
   f=b&-b;b-=f;i=f.bit_length()-1;king=bool(k&f)
   e+=c*V[s if c==1 else 1-s][king][i];m+=c*(175 if king else 100)
 return e+int(m*(24-(p|o).bit_count())/32)
N=0;K=[None]*32
LIMIT=12000
def search(z,d,a,b,ply=0):
 global N
 N+=1
 if N>LIMIT:raise RuntimeError
 if z[4]>=40:return 0
 key=z;old=H.get(key);alpha=a
 if old and old[0]>=d:
  v=old[1]
  if old[2]==0 or old[2]==1 and v>=b or old[2]==-1 and v<=a:return v
 moves=R if ply==0 else gen(z,d<=0)
 if not moves:return -100000+ply
 if z[5]<=0:return 0
 if d<=0 and (not moves[0][2] or d<=-8):return evaluate(z)
 best=-200000;bm=None
 moves.sort(key=lambda m:(old is not None and m[0]==old[3],m[2],(m[1][2]&m[1][1]).bit_count(),m[0]==K[ply]),reverse=True)
 for path,child,c in moves:
  v=-search(child,d-1,-b,-a,ply+1) if bm is None else -search(child,d-1,-a-1,-a,ply+1)
  if bm is not None and a<v<b:v=-search(child,d-1,-b,-a,ply+1)
  if v>best:best=v;bm=path
  a=max(a,v)
  if a>=b:K[ply]=path;break
 if len(H)<100000:H[key]=(d,best,1 if best>=b else -1 if best<=alpha else 0,bm)
 return best
def choose(position,legal,plies=0):
 global H,N,R,K
 if len(legal)==1:return legal[0]
 z=parse(position,plies);allowed=set(legal)
 R=[m for m in gen(z) if ''.join(S[i] for i in m[0]) in allowed]
 if not R:return legal[0]
 H={};N=0;K=[None]*32;answer=R[0][0]
 for depth in range(2,13,2):
  try:search(z,depth,-200000,200000)
  except RuntimeError:break
  answer=H[z][3]
  if abs(H[z][1])>90000:break
 return ''.join(S[i] for i in answer)
def post(route,body):
 req=urllib.request.Request(os.environ['MAKEFUN_ENV_URL']+route,json.dumps(body).encode(),{'Content-Type':'application/json'})
 with urllib.request.urlopen(req) as res:return json.load(res)
def main():
 while True:
  g=post('/game',{})
  if g['status']=='done':break
  while g['status']=='your_move':
   g=post('/move',{'game':g['game'],'move':choose(g['position'],g['legal_moves'],g['plies'])})
  print(g['game'],g['outcome'],g['reason'],file=sys.stderr)
if __name__=='__main__':main()
