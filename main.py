import json,os,sys,urllib.request as u,urllib.error
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("MAKEFUN_ENV_URL not set")
F="abcdefgh"
def P(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:return json.load(u.urlopen(r))
 except u.HTTPError as e:sys.exit(f"{p}: HTTP {e.code} {e.read().decode()}")
S=[-1]*128;J=[-1]*128
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d,(dr,df)in enumerate([(1,-1),(1,1),(-1,-1),(-1,1)]):
  r1=r+dr;f1=f+df
  if 0<=r1<8 and 0<=f1<8:S[s*4+d]=r1*4+(f1>>1)
  r2=r1+dr;f2=f1+df
  if 0<=r2<8 and 0<=f2<8:J[s*4+d]=r2*4+(f2>>1)
C=[0]*32;K=[0]*32
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);m=0
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f in(0,7):m-=1
 if r==0:m+=8 if f in(2,6)else 4 if f==4 else 0
 C[s]=m;K[s]=3*(min(f,7-f)+min(r,7-r))-6
I=10**5;L=500
def b(p):
 B=W=Kk=0
 for s,ch in enumerate(p.split()[0]):
  if ch in"bB":B|=1<<s
  if ch in"BW":Kk|=1<<s
  if ch in"wW":W|=1<<s
 t=p.split()
 return B,W,Kk,t[1]=="w",int(t[2]),int(t[3])if len(t)>3 else 0
def h(B,W,Kk,s):
 sc=0
 for bm,wm in[(B,W),(W,B)]:
  for x,v in[(bm&~Kk,100),(bm&Kk,130)]:
   while x:s_=(x&-x).bit_length()-1;x&=x-1;sc+=v if bm is B else -v
 pc=bin(B|W).count("1")
 if pc<12:sc=sc*(12-pc)//6
 for bm,v in[(B&~Kk,C),(B&Kk,K)]:
  while bm:s_=(bm&-bm).bit_length()-1;bm&=bm-1;sc+=v[s_]
 for wm,v in[(W&~Kk,C),(W&Kk,K)]:
  while wm:s_=(wm&-wm).bit_length()-1;wm&=wm-1;sc-=v[31-s_]
 return sc if s else -sc
def M(B,W,Kk,m,s):
 fm=m>>6;lm=m&63;cp=0
 if abs(lm-fm)>5:
  for d in range(4):
   if J[fm*4+d]==lm:mid=S[fm*4+d];cp=1<<mid;break
 if s:
  W=(W&~(1<<fm))|1<<lm;B&=~cp
 else:
  B=(B&~(1<<fm))|1<<lm;W&=~cp
 if Kk>>fm&1:Kk=(Kk&~(1<<fm))|1<<lm
 elif s and lm<4:Kk|=1<<lm
 elif not s and lm>=28:Kk|=1<<lm
 return B,W,Kk
def g(B,W,Kk,s):
 us=W if s else B;ts=B if s else W;k=Kk;ms=[];cs=[];cap=[]
 def j(p,k_,op,ob,ow,ok,ots):
  if k_:d=range(4)
  else:d=range(2,4)if op else range(2)
  for d_ in d:
   l=J[p*4+d_];m_=S[p*4+d_]
   if l!=-1 and not(ob>>l&1)and not(ow>>l&1)and(ots>>m_&1):
    cs.append(l);cap.append(m_)
    nb,nw,nk=M(ob,ow,ok,p<<6|l,s)
    cr=1 if(s and l<4)or(not s and l>=28)else 0
    if cr: ms.append(cs.copy())
    else:
     l0=len(ms)
     j(l,k_,op,nb,nw,nk,ots&~(1<<m_))
     if len(ms)==l0:ms.append(cs.copy())
    cs.pop();cap.pop()
 for p in range(32):
  if not(us>>p&1):continue
  K=k>>p&1
  cs=[p]
  nb,nw,nk=B,W,Kk
  nb=nb&~(1<<p) if not s else nb
  nw=nw&~(1<<p) if s else nw
  j(p,K,s,nb,nw,nk,ts)
 if ms:return ms
 O=B|W
 for p in range(32):
  if not(us>>p&1):continue
  K=k>>p&1
  if K:d=range(4)
  else:d=range(2,4)if s else range(2)
  for d_ in d:
   l=S[p*4+d_]
   if l!=-1 and not(O>>l&1):ms.append([p,l])
 return ms
def sr(B,W,Kk,s,d,a,b_):
 global N
 if N>=L:return h(B,W,Kk,s),[]
 N+=1
 if d==0:return h(B,W,Kk,s),[]
 bm=[];bs=-I
 for mv in g(B,W,Kk,s):
  nb,nw,nk=B,W,Kk
  for i in range(len(mv)-1):
   nb,nw,nk=M(nb,nw,nk,mv[i]<<6|mv[i+1],s)
  sc,_=sr(nb,nw,nk,not s,d-1,-b_,-a)
  sc=-sc
  if sc>bs:bs=sc;bm=mv
  if bs>a:a=bs
  if a>=b_:break
 return bs,bm
while 1:
 g_=P("/game",{})
 if g_["status"]=="done":break
 while g_["status"]=="your_move":
  B,W,Kk,s,q,p=b(g_["position"])
  print(f"pos={g_['position']} lm={g_['legal_moves']}",file=sys.stderr)
  bm=[]
  for d in range(1,4):
   N=0
   _,m=sr(B,W,Kk,s,d,-I,I)
   if m:bm=m
  ms=''.join(F[((x%4)*2+(x//4%2))]+str(x//4+1)for x in bm)
  print(f"bm={bm} ms={ms}",file=sys.stderr)
  for lv in g_["legal_moves"]:
   if lv.startswith(ms):
    ms=lv
    break
  g_=P("/move",{"game":g_["game"],"move":ms})
 print(f"game {g_['game']}: {g_['outcome']} by {g_['reason']}",file=sys.stderr)
print(f"done: {g_.get('wins')} won, {g_.get('draws')} drawn, {g_.get('losses')} lost",file=sys.stderr)