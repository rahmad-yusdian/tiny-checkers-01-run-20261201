import os,sys,json,urllib.request as r
U=os.getenv("MAKEFUN_ENV_URL","")
R=[i//4 for i in range(32)]
F=[(i%4)*2+(i//4)%2 for i in range(32)]
D=[(-1,-1),(-1,1),(1,-1),(1,1)]
def nb(s,d):
 a=R[s]+D[d][0];f=F[s]+D[d][1]
 return a*4+(f>>1) if 0<=a<8 and 0<=f<8 else -1
ST=[[nb(s,d) for d in range(4)] for s in range(32)]
JM=[[nb(ST[s][d],d) if ST[s][d]>=0 else -1 for d in range(4)] for s in range(32)]
PM=[0]*32;PK=[0]*32
for s in range(32):
 a=R[s];f=F[s]
 PM[s]=5*a+(3 if f in(3,4) else 1 if f in(2,5) else 0)+(6 if a==0 else 0)
 PK[s]=(2 if 2<=f<=5 else 0)+(1 if 2<=a<=5 else 0)
WM=[PM[(7-R[i])*4+(i%4)] for i in range(32)]
WK=[PK[(7-R[i])*4+(i%4)] for i in range(32)]
def ev(b,s):
 t=0
 for i,p in enumerate(b):
  if p==1:t+=100+PM[i]
  elif p==2:t+=170+PK[i]
  elif p==-1:t-=100+WM[i]
  elif p==-2:t-=170+WK[i]
 return t*s
def dr(p,s):
 return range(4) if abs(p)==2 else(range(2,4) if s>0 else range(2))
def jm(b,i,p,s,pa,ca,out):
 a=False
 for d in dr(p,s):
  m=ST[i][d];j=JM[i][d]
  if m>=0 and j>=0 and b[j]==0 and b[m]*s<0:
   a=True;q=b[m];b[m]=0;b[i]=0
   c=abs(p)==1 and(j>=28 if s>0 else j<4)
   n=2*s if c else p;b[j]=n
   if not c:jm(b,j,n,s,pa+(j,),ca+(m,),out)
   else:out.append((pa+(j,),ca+(m,)))
   b[i]=p;b[m]=q;b[j]=0
 if not a and ca:out.append((pa,ca))
def gen(b,s):
 o=[]
 for i,p in enumerate(b):
  if p*s>0:jm(b,i,p,s,(i,),(),o)
 if o:return o
 for i,p in enumerate(b):
  if p*s>0:
   for d in dr(p,s):
    j=ST[i][d]
    if j>=0 and b[j]==0:o.append(((i,j),()))
 return o
def do(b,m):
 pa,ca=m;p=b[pa[0]];cv=tuple(b[c] for c in ca)
 for c in ca:b[c]=0
 b[pa[0]]=0;l=pa[-1]
 b[l]=2*(1 if p>0 else-1) if abs(p)==1 and(l>=28 if p>0 else l<4) else p
 return p,cv
def un(b,m,p,cv):
 pa,ca=m;b[pa[0]]=p;b[pa[-1]]=0
 for c,v in zip(ca,cv):b[c]=v
TT={};N=[0];BUD=60000
Ab=Exception
def qs(b,s,al,be,q,n):
 if n>=40:return 0
 ms=gen(b,s)
 if not ms:return -9999
 st=ev(b,s)
 if st>=be:return be
 if st>al:al=st
 if q==0:return al
 for m in ms:
  if not m[1]:return al
  p,cv=do(b,m);v=-qs(b,-s,-be,-al,q-1,0 if m[1] else n+1);un(b,m,p,cv)
  if v>=be:return be
  if v>al:al=v
 return al
def sr(b,s,d,al,be,pl,n):
 N[0]+=1
 if N[0]>BUD:raise Ab
 if n>=40:return 0
 if d==0:return qs(b,s,al,be,10,n)
 k=(tuple(b),s);e=TT.get(k)
 if e is not None and n<25:
  dd,v,f=e
  if dd>=d:
   if f==0:return v
   if f==1 and v>=be:return v
   if f==2 and v<=al:return v
 ms=gen(b,s)
 if not ms:return -9999+pl
 ms.sort(key=lambda m:(-sum(abs(b[c]) for c in m[1]),-len(m[1])))
 a0=al;best=-99999
 for m in ms:
  p,cv=do(b,m);v=-sr(b,-s,d-1,-be,-al,pl+1,0 if m[1] else n+1);un(b,m,p,cv)
  if v>best:best=v
  if best>al:al=best
  if al>=be:break
 if len(TT)>200000:TT.clear()
 if n<25:TT[k]=(d,best,0 if best>a0 and best<be else(1 if best>=be else 2))
 return best
def choose(pos,legal):
 z=pos.split();b=[0]*32
 mp={".":0,"b":1,"B":2,"w":-1,"W":-2}
 for i,ch in enumerate(z[0]):b[i]=mp[ch]
 s=1 if z[1]=="b" else-1
 if len(legal)==1:return legal[0]
 ms=[]
 for mv in legal:
  pa=tuple((ord(mv[i+1])-49)*4+((ord(mv[i])-97)>>1) for i in range(0,len(mv),2))
  ca=[]
  for a,c in zip(pa,pa[1:]):
   if abs(R[a]-R[c])==2:ca.append((R[a]+R[c])//2*4+((F[a]+F[c])//2>>1))
  ms.append((pa,tuple(ca)))
 best=ms[0]
 for dep in range(4,9):
  N[0]=0;al=-99999;cb=best;cv=-99999
  try:
   for m in ms:
    p,c=do(b,m);v=-sr(b,-s,dep-1,-99999,-al,1,0 if m[1] else int(z[2])+1);un(b,m,p,c)
    if v>cv:cv=v;cb=m
    if v>al:al=v
   best=cb
  except Ab:
   break
  ms.sort(key=lambda m:0 if m==best else 1)
 return "".join("abcdefgh"[F[x]]+str(R[x]+1) for x in best[0])
def post(p,body):
 q=r.Request(U+p,data=json.dumps(body).encode())
 try:
  with r.urlopen(q) as w:return json.load(w)
 except r.error.HTTPError as e:
  sys.exit(str(e.code))
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print(g["game"],g["outcome"],g["reason"],file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
