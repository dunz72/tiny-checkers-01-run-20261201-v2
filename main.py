import os,json,urllib.request
U=os.environ['MAKEFUN_ENV_URL']
BD=20000
N=[[] for _ in range(32)];J=[[] for _ in range(32)];MID=[[0]*32 for _ in range(32)]
for i in range(32):
 r=i//4;f=(i&3)*2+(r&1)
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:
   j=a*4+(b-(a&1))//2;N[i].append((j,dr))
   c,d=r+2*dr,f+2*df
   if 0<=c<8 and 0<=d<8:
    k=c*4+(d-(c&1))//2;J[i].append((j,k,dr));MID[i][k]=j
MP={'.':0,'b':1,'B':2,'w':-1,'W':-2}
TT={};HH=[0]*1024;ND=[0]
class A(Exception):pass
def nm(i):
 r=i//4;return chr(97+(i&3)*2+(r&1))+str(r+1)
def ni(n):
 f=ord(n[0])-97;r=int(n[1])-1;return r*4+(f-(r&1))//2
def ev(b,s):
 t=0;cb=0;cw=0
 for i,p in enumerate(b):
  if p==0:continue
  if p>0:cb+=1
  else:cw+=1
  v=100 if abs(p)==1 else 150
  r=i//4
  if abs(p)==1:
   v+=6*r if p>0 else 6*(7-r)
   if 12<=i<20:v+=4
  for j,dr in N[i]:
   if b[j]==0 and (abs(p)==2 or dr==(1 if p>0 else -1)):v+=1 if abs(p)==2 else 2
  if p>0 and r==0:v+=4
  if p<0 and r==7:v+=4
  t+=v if p>0 else -v
 if cb<=3 or cw<=3:
  for p in b:
   if abs(p)==2:t+=20 if p>0 else -20
 t+=t*abs(t)//600
 return t*s
def jumps(b,s,i,path,out):
 p=b[i]
 for j,k,dr in J[i]:
  if abs(p)==1 and dr!=s:continue
  if b[j]*s<0 and b[k]==0:
   v=b[j];b[i]=0;b[j]=0;b[k]=p
   q=path+(k,);r=k//4
   if abs(p)==1 and r==(7 if s>0 else 0):out.append(q)
   else:
    n=len(out);jumps(b,s,k,q,out)
    if len(out)==n:out.append(q)
   b[i]=p;b[j]=v;b[k]=0
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:jumps(b,s,i,(i,),c)
 if c:return c,1
 m=[]
 for i,p in enumerate(b):
  if p*s<=0:continue
  for j,dr in N[i]:
   if b[j]==0 and (abs(p)==2 or dr==s):m.append((i,j))
 return m,0
def val(m,b):
 v=0
 for t in range(len(m)-1):
  j=MID[m[t]][m[t+1]]
  if j:v+=150 if abs(b[j])==2 else 100
 return v
def ap(b,m):
 cp=[];p=b[m[0]]
 for t in range(len(m)-1):
  j=MID[m[t]][m[t+1]]
  if j:cp.append((j,b[j]));b[j]=0
 b[m[0]]=0
 r=m[-1]//4
 if abs(p)==1 and r==(7 if p>0 else 0):b[m[-1]]=p*2
 else:b[m[-1]]=p
 return cp,p
def un(b,m,cp,p):
 b[m[0]]=p;b[m[-1]]=0
 for j,v in cp:b[j]=v
def od(ms,cp,b):ms.sort(key=lambda m:(val(m,b) if cp else 0,HH[m[0]*32+m[1]]),reverse=True)
def search(b,s,d,a,be,pl):
 ND[0]+=1
 if ND[0]>BD:raise A
 k=(tuple(b),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 ms,cp=gen(b,s)
 if not ms:return -99999+pl
 if d<=0 and not cp:return ev(b,s)
 od(ms,cp,b)
 if e and e[3] and e[3] in ms:
  ms.remove(e[3]);ms.insert(0,e[3])
 ao=a;best=-10**9;bm=ms[0]
 for m in ms:
  cap,p=ap(b,m)
  v=-search(b,-s,d-1,-be,-a,pl+1)
  un(b,m,cap,p)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:
   HH[m[0]*32+m[1]]+=d*d+1
   TT[k]=(d,best,1,bm);return best
 TT[k]=(d,best,0 if best>ao else 2,bm)
 return best
def rt(b,s,d,ms,cp,hs):
 od(ms,cp,b)
 best=-10**9;bm=ms[0];a=-10**9
 for m in ms:
  cap,p=ap(b,m);q=(tuple(b),-s)
  v=-search(b,-s,d-1,-10**9,-a,1)
  un(b,m,cap,p)
  n=hs.get(q,0)
  if n==1:v-=80
  elif n>=2:v-=250
  if v>best:best=v;bm=m
  if v>a:a=v
 return best,bm
def root(b,s,hs):
 b=list(b)
 ms,cp=gen(b,s)
 if len(ms)==1:return ms[0]
 best=ms[0];ND[0]=0
 for d in range(1,13):
  try:
   sc,bm=rt(b,s,d,ms,cp,hs);best=bm
  except A:break
 return best
def parse(pos):
 a=pos.split();b=[0]*32
 for i,ch in enumerate(a[0]):b[i]=MP[ch]
 return b,1 if a[1]=='b' else -1
def hist(g):
 b,s=parse(g['start_position'])
 h={(tuple(b),s):1}
 for mv in g['moves']:
  ap(b,[ni(mv[i:i+2]) for i in range(0,len(mv),2)])
  s=-s;q=(tuple(b),s);h[q]=h.get(q,0)+1
 return h
def post(p,o):
 r=urllib.request.Request(U+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
 return json.loads(urllib.request.urlopen(r).read())
while True:
 g=post('/game',{})
 if g.get('status')=='done':break
 while g.get('status')=='your_move':
  lg=g.get('legal_moves') or []
  if not lg:
   g=post('/resign',{'game':g['game']});break
  if len(lg)==1:mv=lg[0]
  else:
   b,s=parse(g['position'])
   mv=''.join(nm(x) for x in root(b,s,hist(g)))
  g=post('/move',{'game':g['game'],'move':mv})
